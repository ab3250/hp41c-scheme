;;;; hp41/functions.scm -- the built-in functions
;;;; hp41c-scheme v1.1.0 -- made by Claude AI
;;;
;;; Three dispatch tables: functions that only use the stack, functions
;;; that use the rest of the machine, and functions that ask for a
;;; number, such as STO 05.

(define-library (hp41 functions)

  (export builtin-function builtin-names
          find-question
          find-asking asking-width asking-stack? asking-question?
          run-asking
          argument-word->place
          combine-names)

  (import (scheme base)
          (scheme inexact)
          (hp41 number)
          (hp41 stack)
          (hp41 math)
          (hp41 machine))

  (begin

    ;;; --- Functions of the stack --------------------------------------

    (define (one-number operation)
      (lambda (s) (stack-apply-1 s operation)))

    (define (two-number operation)
      (lambda (s) (stack-apply-2 s operation)))

    ;; The dispatch table: a key's name, and a procedure from stack to
    ;; stack.  To build in a new function, add a line here.
    (define stack-functions
      (list (cons 'enter stack-enter)
            (cons 'clx   stack-clear-x)
            (cons 'clst  stack-clear)
            (cons 'x<>y  stack-swap)
            (cons 'rdn   stack-roll-down)
            (cons 'r^    stack-roll-up)
            (cons 'lastx stack-recall-last-x)
            (cons 'chs   stack-change-sign)
            (cons '+     (two-number hp+))
            (cons '-     (two-number hp-))
            (cons '*     (two-number hp*))
            (cons '/     (two-number hp/))
            (cons 'y^x   (two-number hp-power))
            (cons '1/x   (one-number hp-inverse))
            (cons 'x^2   (one-number hp-square))
            (cons 'sqrt  (one-number hp-sqrt))
            (cons 'int   (one-number hp-int))
            (cons 'frc   (one-number hp-frc))
            (cons 'abs   (one-number hp-abs))
            (cons 'mod   (two-number hp-mod))
            (cons 'ln    (one-number hp-ln))
            (cons 'e^x   (one-number hp-exp))
            (cons 'log   (one-number hp-log))
            (cons '10^x  (one-number hp-exp10))
            (cons 'sin   (one-number hp-sin))
            (cons 'cos   (one-number hp-cos))
            (cons 'tan   (one-number hp-tan))
            (cons 'asin  (one-number hp-asin))
            (cons 'acos  (one-number hp-acos))
            (cons 'atan  (one-number hp-atan))
            (cons 'pi    (lambda (s) (stack-push s hp-pi)))
            ;; Y keeps its value, so "50 enter 10 % +" adds 10 percent.
            (cons '%     (lambda (s)
                           (stack-apply-1
                            s (lambda (x) (percent-of (stack-y s) x)))))
            ;; X is x or the radius, and Y is y or the angle.
            (cons 'p-r   (lambda (s)
                           (stack-apply-pair s polar->x polar->y)))
            (cons 'r-p   (lambda (s)
                           (stack-apply-pair s xy->radius xy->angle)))))

    (define hundred (exact->hp 100))

    (define (percent-of base percent)
      (hp/ (hp* base percent) hundred))

    ;;; --- Functions of the whole machine ------------------------------

    ;; Statistics live in registers 11 to 16, as on the real calculator:
    ;; sum of x, x squared, y, y squared, xy, and the count n.
    (define first-sum 11)
    (define count-register 16)

    ;; Add this point to the sums, or take it away again.  X becomes the
    ;; count, with stack lift off, ready for the next point.
    (define (sum-point add)
      (lambda (m)
        (let* ((s (machine-stack m))
               (x (stack-x s))
               (y (stack-y s)))
          (let loop ((m m)
                     (place first-sum)
                     (values (list x (hp* x x) y (hp* y y) (hp* x y)
                                   (exact->hp 1))))
            (if (null? values)
                (with-stack m (stack-show-count
                               s (machine-ref m count-register)))
                (loop (machine-store m place
                                     (add (machine-ref m place)
                                          (car values)))
                      (+ place 1)
                      (cdr values)))))))

    (define (clear-sums m)
      (let loop ((m m) (place first-sum))
        (if (> place count-register)
            m
            (loop (machine-store m place (exact->hp 0)) (+ place 1)))))

    ;; MEAN and SDEV put the answer for x in X and for y in Y.
    ;; formula takes the sum, the sum of squares and the count.
    (define (statistic formula)
      (lambda (m)
        (define (sum place) (hp->exact (machine-ref m place)))
        (define (answer sum-place)
          (lambda (x y)
            (real->hp (formula (sum sum-place)
                               (sum (+ sum-place 1))
                               (sum count-register)))))
        (with-stack m (stack-apply-pair (machine-stack m)
                                        (answer 11)
                                        (answer 13)))))

    (define (mean sum squares n)
      (if (zero? n) (fail "DATA ERROR") (/ sum n)))

    (define (deviation sum squares n)
      (if (<= n 1)
          (fail "DATA ERROR")
          (sqrt (/ (- squares (/ (* sum sum) n)) (- n 1)))))

    (define machine-functions
      (list (cons 'clrg clear-registers)
            (cons 's+   (sum-point hp+))
            (cons 's-   (sum-point hp-))
            (cons 'cls  clear-sums)
            (cons 'mean (statistic mean))
            (cons 'sdev (statistic deviation))
            (cons 'all  (lambda (m) (with-format m 'all 0)))
            (cons 'beep (lambda (m) (with-beep m #t)))
            (cons 'cla  (lambda (m) (with-alpha m "")))
            (cons 'aview (lambda (m) (with-notice m (machine-alpha m))))))

    ;; One table of functions from machine to machine.
    (define functions
      (append (map (lambda (pair) (cons (car pair) (on-stack (cdr pair))))
                   stack-functions)
              machine-functions))

    (define (builtin-function name)
      (let ((found (assq name functions)))
        (and found (cdr found))))

    ;;; --- Questions ---------------------------------------------------

    ;; A question returns a pair: the answer and the next machine.  From
    ;; the keyboard you see YES or NO.  In a program, NO skips a step.

    (define (compare test)
      (lambda (m)
        (let ((s (machine-stack m)))
          (cons (test (hp->exact (stack-x s)) (hp->exact (stack-y s)))
                m))))

    (define (compare-zero test)
      (lambda (m)
        (cons (test (hp->exact (stack-x (machine-stack m))) 0)
              m)))

    (define (different? a b) (not (= a b)))

    (define questions
      (list (cons 'x=y?  (compare =))
            (cons 'x!=y? (compare different?))
            (cons 'x<y?  (compare <))
            (cons 'x<=y? (compare <=))
            (cons 'x>y?  (compare >))
            (cons 'x=0?  (compare-zero =))
            (cons 'x!=0? (compare-zero different?))
            (cons 'x<0?  (compare-zero <))
            (cons 'x<=0? (compare-zero <=))
            (cons 'x>0?  (compare-zero >))))

    (define (find-question name)
      (let ((found (assq name questions)))
        (and found (cdr found))))

    ;; ISG and DSE count in a register that holds iiiii.fffcc: the
    ;; counter, where to stop, and the step.  1.01002 counts 1 3 5 7 9.
    ;; No step means 1.
    (define (count-with next-count go-on?)
      (lambda (m place)
        (let* ((value   (hp->exact (machine-ref m place)))
               (counter (truncate value))
               (rest    (abs (- value counter)))
               (stop    (floor (* rest 1000)))
               (step    (modulo (floor (* rest 100000)) 100))
               (new     (next-count counter (if (zero? step) 1 step))))
          (cons (go-on? new stop)
                (machine-store m place
                               (exact->hp (if (negative? new)
                                              (- new rest)
                                              (+ new rest))))))))

    ;;; --- Functions that ask for a number -----------------------------

    ;; width:  how many digits to wait for
    ;; stack?: may the answer be a stack letter instead, as in STO Y?
    ;; run:    a procedure from machine and place to machine
    ;; question?: then run returns a pair instead, like other questions
    (define-record-type asking
      (make-full-asking name width stack? question? run)
      asking?
      (name   asking-name)
      (width  asking-width)
      (stack? asking-stack?)
      (question? asking-question?)
      (run    asking-run))

    (define (make-asking name width stack? run)
      (make-full-asking name width stack? #f run))
    (define (make-asking-question name stack? run)
      (make-full-asking name 2 stack? #t run))

    (define (run-asking a m place)
      ((asking-run a) m place))

    (define (x-of m) (stack-x (machine-stack m)))

    ;; STO, or ST+ and friends, which combine X with what is there.
    (define (store-with operation)
      (lambda (m place)
        (machine-store m place (operation (machine-ref m place) (x-of m)))))

    (define (recall m place)
      (with-stack m (stack-push (machine-stack m) (machine-ref m place))))

    (define (view m place)
      (with-notice m (show-number m (machine-ref m place))))

    ;; ARCL adds a number, as displayed, to the ALPHA register.
    (define (alpha-recall m place)
      (with-alpha m (string-append (machine-alpha m)
                                   (show-number m (machine-ref m place)))))

    (define (format-as style)
      (lambda (m digits) (with-format m style digits)))

    ;; You may change flags 0 to 29.  The calculator owns the rest, but
    ;; you may look at them.
    (define (change-flag on?)
      (lambda (m number)
        (if (> number 29)
            (fail "NONEXISTENT")
            (set-flag m number on?))))

    (define (ask-flag wanted?)
      (lambda (m number)
        (if (> number 55)
            (fail "NONEXISTENT")
            (cons (eq? (machine-flag? m number) wanted?) m))))

    (define asking-functions
      (list (make-asking 'sto  2 #t (store-with (lambda (old x) x)))
            (make-asking 'st+  2 #t (store-with hp+))
            (make-asking 'st-  2 #t (store-with hp-))
            (make-asking 'st*  2 #t (store-with hp*))
            (make-asking 'st/  2 #t (store-with hp/))
            (make-asking 'rcl  2 #t recall)
            (make-asking 'view 2 #t view)
            (make-asking 'arcl 2 #t alpha-recall)
            (make-asking 'fix  1 #f (format-as 'fix))
            (make-asking 'sci  1 #f (format-as 'sci))
            (make-asking 'eng  1 #f (format-as 'eng))
            (make-asking 'sf   2 #f (change-flag #t))
            (make-asking 'cf   2 #f (change-flag #f))
            (make-asking-question 'fs? #f (ask-flag #t))
            (make-asking-question 'fc? #f (ask-flag #f))
            (make-asking-question 'isg #t (count-with + <=))
            (make-asking-question 'dse #t (count-with - >))))

    ;; The asking function with this name, or #f.
    (define (find-asking name)
      (let loop ((rest asking-functions))
        (cond ((null? rest) #f)
              ((eq? (asking-name (car rest)) name) (car rest))
              (else (loop (cdr rest))))))

    ;; STO then + means ST+.  Returns the new name, or #f.
    (define (combine-names name key)
      (and (eq? name 'sto)
           (let ((found (assq key '((+ . st+) (- . st-)
                                    (* . st*) (/ . st/)))))
             (and found (cdr found)))))

    ;; The place a typed word stands for: "5" -> 5, "y" -> y.  Returns
    ;; #f if this function can't use it.
    (define (argument-word->place a word)
      (let ((letter (assoc word '(("x" . x) ("y" . y) ("z" . z)
                                  ("t" . t) ("l" . l)))))
        (cond (letter (and (asking-stack? a) (cdr letter)))
              ((and (<= 1 (string-length word) (asking-width a))
                    (all-digits? word))
               (string->number word))
              (else #f))))

    (define (all-digits? word)
      (let loop ((chars (string->list word)))
        (or (null? chars)
            (and (char<=? #\0 (car chars) #\9)
                 (loop (cdr chars))))))

    ;; Every built-in name, for help and to keep them from being reused.
    (define builtin-names
      (append (map car functions)
              (map car questions)
              (map asking-name asking-functions)))))
