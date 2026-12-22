;;;; hp41/calc.scm -- what each key does
;;;; hp41c-scheme v0.6.0 -- made by Claude AI
;;;
;;; The whole calculator is one value.  Pressing a key gives you the
;;; next calculator:
;;;
;;;     (calc-press calculator key) -> calculator
;;;
;;; There is no terminal or window code here.  The terminal program and
;;; the GTK window will both just send keys and show calc-display.
;;;
;;; Keys are characters for digit entry (#\0 .. #\9 and #\.) and
;;; symbols for everything else (enter, chs, +, ...).

(define-library (hp41 calc)

  (export new-calc calc?
          calc-press calc-end-entry
          calc-stack calc-display calc-message
          calc-entering?
          calc-key? calc-function calc-function-names calc-added-names
          calc-add-function calc-can-add?)

  (import (scheme base)
          (hp41 number)
          (hp41 stack)
          (hp41 math)
          (hp41 display))

  (begin

    ;;; --- The calculator ----------------------------------------------

    (define-record-type calc
      (make-calc stack entry message added)
      calc?
      (stack   calc-stack)
      (entry   calc-entry)              ; the number being typed, or #f
      (message calc-message)            ; an error to show, or #f
      (added   calc-added))             ; functions loaded from files

    (define new-calc (make-calc empty-stack #f #f '()))

    ;; The calculator after a key: a new stack, entry and message.  The
    ;; loaded functions always carry over.
    (define (next c stack entry message)
      (make-calc stack entry message (calc-added c)))

    (define (calc-entering? c)
      (and (calc-entry c) #t))

    ;;; --- A number being typed ----------------------------------------

    ;; We keep the text exactly as typed, because "1.50" and "1.5" are
    ;; the same number but must look different while you type.
    (define-record-type entry
      (make-entry minus? mantissa exponent-minus? exponent)
      entry?
      (minus?          entry-minus?)
      (mantissa        entry-mantissa)          ; "12.5"
      (exponent-minus? entry-exponent-minus?)
      (exponent        entry-exponent))         ; "3", or #f before EEX

    (define blank-entry (make-entry #f "" #f #f))

    (define (with-mantissa e text)
      (make-entry (entry-minus? e) text
                  (entry-exponent-minus? e) (entry-exponent e)))

    (define (with-exponent e text)
      (make-entry (entry-minus? e) (entry-mantissa e)
                  (and text (entry-exponent-minus? e)) text))

    (define (entry->string e)
      (string-append (if (entry-minus? e) "-" "")
                     (entry-mantissa e)
                     (if (entry-exponent e) " E" "")
                     (if (entry-exponent-minus? e) "-" "")
                     (or (entry-exponent e) "")))

    ;; The value so far.  Two things are legal to type but are not yet
    ;; numbers: a lone "." (call it zero) and an empty exponent, as in
    ;; "2 E" (call it E0).
    (define (entry->hp e)
      (if (zero? (digit-count (entry-mantissa e)))
          (exact->hp 0)
          (string->hp
           (string-append
            (if (entry-minus? e) "-" "")
            (entry-mantissa e)
            "e"
            (if (entry-exponent-minus? e) "-" "")
            (if (member (entry-exponent e) '(#f "")) "0" (entry-exponent e))))))

    ;; 9999 EEX 97 is out of range, but the next key may be CHS, which
    ;; makes it fine.  So X holds zero for now, and finish-entry reports
    ;; the problem if it is still there when typing ends.
    (define (entry->hp-so-far e)
      (guard (problem ((hp-error? problem) (exact->hp 0)))
        (entry->hp e)))

    ;;; --- Typing: the state machine -----------------------------------

    ;; Each of these takes the entry so far and returns the next one.
    ;; Which part a key changes depends on the state: an entry whose
    ;; exponent is #f is still in its mantissa.

    (define (digit-count text)
      (string-length (string-without-point text)))

    (define (string-without-point text)
      (let loop ((chars (string->list text)) (kept '()))
        (cond ((null? chars) (list->string (reverse kept)))
              ((char=? (car chars) #\.) (loop (cdr chars) kept))
              (else (loop (cdr chars) (cons (car chars) kept))))))

    (define (has-point? text)
      (< (digit-count text) (string-length text)))

    (define (add-char text c)
      (string-append text (string c)))

    ;; Ten digits in the mantissa, two in the exponent.  Extra digits
    ;; are ignored.
    (define (type-digit e c)
      (let ((exponent (entry-exponent e))
            (mantissa (entry-mantissa e)))
        (cond ((and exponent (< (string-length exponent) 2))
               (with-exponent e (add-char exponent c)))
              (exponent e)
              ((< (digit-count mantissa) 10)
               (with-mantissa e (add-char mantissa c)))
              (else e))))

    (define (type-point e)
      (if (or (entry-exponent e) (has-point? (entry-mantissa e)))
          e
          (with-mantissa e (add-char (entry-mantissa e) #\.))))

    ;; EEX with nothing typed yet means 1 EEX.
    (define (type-eex e)
      (cond ((entry-exponent e) e)
            ((string=? (entry-mantissa e) "")
             (with-exponent (with-mantissa e "1") ""))
            (else (with-exponent e ""))))

    (define (type-chs e)
      (if (entry-exponent e)
          (make-entry (entry-minus? e) (entry-mantissa e)
                      (not (entry-exponent-minus? e)) (entry-exponent e))
          (make-entry (not (entry-minus? e)) (entry-mantissa e) #f #f)))

    (define (drop-last text)
      (substring text 0 (- (string-length text) 1)))

    ;; Returns #f when there is nothing left.
    (define (type-back e)
      (let ((exponent (entry-exponent e))
            (mantissa (entry-mantissa e)))
        (cond ((not exponent)
               (and (> (string-length mantissa) 1)
                    (with-mantissa e (drop-last mantissa))))
              ((string=? exponent "") (with-exponent e #f))
              (else (with-exponent e (drop-last exponent))))))

    ;;; --- Typing: joining it to the stack -----------------------------

    ;; The first key of a number lifts the stack.  After that, X always
    ;; holds the value typed so far, so functions can simply use it.
    (define (press-entry-key c edit)
      (let* ((typing? (calc-entry c))
             (stack   (if typing?
                          (calc-stack c)
                          (stack-push (calc-stack c) (exact->hp 0))))
             (entry   (edit (or typing? blank-entry))))
        (if entry
            (next c (stack-set-x stack (entry->hp-so-far entry)) entry #f)
            (next c (stack-clear-x stack) #f #f))))

    ;; Stop typing.  The value is already in X, so there is only the
    ;; range left to check: entry->hp raises an error if it is too big.
    (define (finish-entry c)
      (when (calc-entry c)
        (entry->hp (calc-entry c)))
      (next c (calc-stack c) #f (calc-message c)))

    ;;; --- Functions ---------------------------------------------------

    (define (one-number operation)
      (lambda (s) (stack-apply-1 s operation)))

    (define (two-number operation)
      (lambda (s) (stack-apply-2 s operation)))

    ;; The dispatch table: a key's name, and a procedure from stack to
    ;; stack.  To build in a new function, add a line here.
    (define functions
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

    ;; Find a function by name, or #f.  Built-in ones come first.
    (define (calc-function c name)
      (let ((found (or (assq name functions)
                       (assq name (calc-added c)))))
        (and found (cdr found))))

    ;; Loaded functions, oldest first.
    (define (calc-added-names c)
      (reverse (map car (calc-added c))))

    (define (calc-function-names c)
      (append (map car functions) (calc-added-names c)))

    ;; Loaded functions may replace each other, but not these.
    (define reserved '(eex back load help quit lbl end))

    (define (calc-can-add? name)
      (not (or (assq name functions) (memq name reserved))))

    ;; A calculator with one more function.  An old one of the same name
    ;; is dropped, so you can edit a file and load it again.
    (define (calc-add-function c name procedure)
      (unless (calc-can-add? name)
        (error "name is built in" name))
      (make-calc (calc-stack c) (calc-entry c) (calc-message c)
                 (cons (cons name procedure)
                       (remove-name name (calc-added c)))))

    (define (remove-name name table)
      (cond ((null? table) '())
            ((eq? (car (car table)) name) (cdr table))
            (else (cons (car table) (remove-name name (cdr table))))))

    (define (press-function c name)
      (let ((function (calc-function c name)))
        (if function
            (next c (function (calc-stack c)) #f #f)
            (with-message c "NONEXISTENT"))))

    ;;; --- Pressing a key ----------------------------------------------

    (define (with-message c text)
      (next c (calc-stack c) #f text))

    (define (digit-key? key)
      (and (char? key) (char<=? #\0 key #\9)))

    (define (calc-key? c key)
      (or (digit-key? key)
          (and (memv key '(#\. eex back)) #t)
          (and (calc-function c key) #t)))

    (define (press-key c key)
      (cond ((digit-key? key)
             (press-entry-key c (lambda (e) (type-digit e key))))
            ((eqv? key #\.) (press-entry-key c type-point))
            ((eq? key 'eex) (press-entry-key c type-eex))
            ;; These two edit a number being typed, and otherwise act
            ;; on X.
            ((and (eq? key 'chs) (calc-entry c))
             (press-entry-key c type-chs))
            ((eq? key 'back)
             (if (calc-entry c)
                 (press-entry-key c type-back)
                 (press-function c 'clx)))
            (else (press-function (finish-entry c) key))))

    ;; Take a step.  If it fails, keep the old stack and show why.
    (define (try c step)
      (guard (e ((hp-error? e) (with-message c (hp-error-message e))))
        (step c)))

    ;; Any key clears a message.  The back key does only that.
    (define (calc-press c key)
      (if (and (calc-message c) (eq? key 'back))
          (next c (calc-stack c) #f #f)
          (try c (lambda (c) (press-key c key)))))

    ;; Finish a number without pressing a function.  The next digit
    ;; starts a new number.
    (define (calc-end-entry c)
      (try c finish-entry))

    ;;; --- What to show ------------------------------------------------

    (define (calc-display c)
      (cond ((calc-message c))
            ((calc-entry c) => entry->string)
            (else (hp->display (stack-x (calc-stack c))))))))
