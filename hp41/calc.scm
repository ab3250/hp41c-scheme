;;;; hp41/calc.scm -- what each key does
;;;; hp41c-scheme v0.8.0 -- made by Claude AI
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
          calc-press calc-end-entry calc-run
          calc-enter-number calc-answer calc-answer-name
          calc-machine calc-stack calc-display calc-message
          calc-entering? calc-asking? calc-wants-letter?
          calc-wants-text? calc-wants-name? calc-wants-key?
          calc-user? calc-assigned
          calc-key? calc-function calc-function-names calc-added-names
          calc-add-function calc-can-add?)

  (import (scheme base)
          (scheme char)
          (hp41 number)
          (hp41 stack)
          (hp41 machine)
          (hp41 functions))

  (begin

    ;;; --- The calculator ----------------------------------------------

    (define-record-type calc
      (make-calc machine entry prompt message setup)
      calc?
      (machine calc-machine)
      (entry   calc-entry)              ; the number being typed, or #f
      (prompt  calc-prompt)             ; what we are waiting for, or #f
      (message calc-message)            ; an error to show, or #f
      (setup   calc-setup))

    ;; How you have arranged your calculator.  No key press can lose it.
    (define-record-type setup
      (make-setup added user? assignments)
      setup?
      (added       setup-added)         ; functions loaded from files
      (user?       setup-user?)         ; is USER mode on?
      (assignments setup-assignments))  ; (key . function name) pairs

    (define new-calc
      (make-calc new-machine #f #f #f (make-setup '() #f '())))

    (define (calc-stack c) (machine-stack (calc-machine c)))
    (define (calc-added c) (setup-added (calc-setup c)))
    (define (calc-user? c) (setup-user? (calc-setup c)))

    ;; The calculator after a key.  At most one of entry, prompt and
    ;; message is in use.
    (define (next c machine entry prompt message)
      (make-calc machine entry prompt message (calc-setup c)))

    (define (with-setup c setup)
      (make-calc (calc-machine c) (calc-entry c) (calc-prompt c)
                 (calc-message c) setup))

    ;; Nothing going on: just show X.
    (define (at-rest c machine)
      (next c machine #f #f #f))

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
            (next c
                  (with-stack (calc-machine c)
                              (stack-set-x stack (entry->hp-so-far entry)))
                  entry #f #f)
            (at-rest c (with-stack (calc-machine c)
                                   (stack-clear-x stack))))))

    ;; Stop typing.  The value is already in X, so there is only the
    ;; range left to check: entry->hp raises an error if it is too big.
    (define (finish-entry c)
      (when (calc-entry c)
        (entry->hp (calc-entry c)))
      (next c (calc-machine c) #f (calc-prompt c) (calc-message c)))

    ;;; --- Functions ---------------------------------------------------

    ;; Find a function by name, or #f.  Built-in ones come first.
    (define (calc-function c name)
      (or (builtin-function name)
          (let ((found (assq name (calc-added c))))
            (and found (cdr found)))))

    ;; Loaded functions, oldest first.
    (define (calc-added-names c)
      (reverse (map car (calc-added c))))

    (define (calc-function-names c)
      (append builtin-names (calc-added-names c)))

    ;; Loaded functions may replace each other, but not these.
    (define reserved
      '(eex back load help quit lbl end xeq asn user alpha prgm catalog))

    (define (calc-can-add? name)
      (not (or (memq name builtin-names) (memq name reserved))))

    ;; A calculator with one more function.  An old one of the same name
    ;; is dropped, so you can edit a file and load it again.
    (define (calc-add-function c name procedure)
      (unless (calc-can-add? name)
        (error "name is built in" name))
      (with-setup c (make-setup (cons (cons name procedure)
                                      (remove-key name (calc-added c)))
                                (calc-user? c)
                                (setup-assignments (calc-setup c)))))

    ;; A table of pairs without the one for this key.
    (define (remove-key key table)
      (cond ((null? table) '())
            ((eqv? (car (car table)) key) (cdr table))
            (else (cons (car table) (remove-key key (cdr table))))))

    (define (press-function c name)
      (let ((function (calc-function c name)))
        (cond (function
               (at-rest c (function (calc-machine c))))
              ((find-asking name)
               (with-prompt c (make-prompt name "" #f)))
              (else (with-message c "NONEXISTENT")))))

    ;;; --- Asking for a number -----------------------------------------

    ;; STO is not finished until you say where.  A prompt remembers what
    ;; you have answered so far.
    (define-record-type prompt
      (make-prompt name digits letter?)
      prompt?
      (name    prompt-name)
      (digits  prompt-digits)           ; "0" while waiting for the 5
      (letter? prompt-letter?))         ; was "." pressed, for STO . Y ?

    (define (with-prompt c p)
      (next c (calc-machine c) #f p #f))

    (define (calc-asking? c)
      (prompt? (calc-prompt c)))

    (define (calc-wants-letter? c)
      (and (calc-asking? c) (prompt-letter? (calc-prompt c))))

    ;; A key pressed while a prompt is showing.  Keys that make no sense
    ;; here are ignored.
    (define (press-answer c key)
      (let* ((p      (calc-prompt c))
             (name   (prompt-name p))
             (digits (prompt-digits p))
             (asking (find-asking name)))
        (cond ((and (symbol? key) (memq key '(x y z t l)))
               (if (asking-stack? asking) (answer c key) c))
              ((eq? key 'back)
               (cond ((prompt-letter? p)
                      (with-prompt c (make-prompt name "" #f)))
                     ((string=? digits "") (at-rest c (calc-machine c)))
                     (else
                      (with-prompt c (make-prompt name (drop-last digits)
                                                  #f)))))
              ((prompt-letter? p) c)
              ((digit-key? key)
               (let ((digits (add-char digits key)))
                 (if (= (string-length digits) (asking-width asking))
                     (answer c (string->number digits))
                     (with-prompt c (make-prompt name digits #f)))))
              ((not (string=? digits "")) c)
              ((and (eqv? key #\.) (asking-stack? asking))
               (with-prompt c (make-prompt name "" #t)))
              ((combine-names name key)
               => (lambda (name)
                    (with-prompt c (make-prompt name "" #f))))
              (else c))))

    ;; We have the whole answer, so run the function.
    (define (answer c place)
      (at-rest c (run-asking (find-asking (prompt-name (calc-prompt c)))
                             (calc-machine c)
                             place)))

    ;; Answer with a whole word at once, for the terminal: "5" or "y".
    (define (calc-answer c word)
      (let* ((asking (find-asking (prompt-name (calc-prompt c))))
             (place  (argument-word->place asking word)))
        (if place
            (try c (lambda (c) (answer c place)))
            (with-message c "NONEXISTENT"))))

    ;; "STO __", "STO 0_", "STO ST _"
    (define (prompt->string p)
      (let ((blanks (- (asking-width (find-asking (prompt-name p)))
                       (string-length (prompt-digits p)))))
        (string-append (string-map char-upcase
                                   (symbol->string (prompt-name p)))
                       " "
                       (if (prompt-letter? p)
                           "ST _"
                           (string-append (prompt-digits p)
                                          (make-string blanks #\_))))))

    ;;; --- Asking for a name: XEQ and ASN ------------------------------

    ;; XEQ ALPHA c u b e ALPHA runs cube.  ASN takes a name the same way.
    (define-record-type naming
      (make-naming verb text alpha?)
      naming?
      (verb   naming-verb)              ; xeq or asn
      (text   naming-text)              ; "CUB" so far
      (alpha? naming-alpha?))           ; has ALPHA been pressed?

    ;; ASN has its name and waits for the key to put it on.
    (define-record-type assigning
      (make-assigning name)
      assigning?
      (name assigning-name))            ; #f clears the key

    (define (calc-wants-name? c) (naming? (calc-prompt c)))
    (define (calc-wants-key? c) (assigning? (calc-prompt c)))

    ;; Are letters wanted right now, for a name or the ALPHA register?
    (define (calc-wants-text? c)
      (let ((p (calc-prompt c)))
        (or (writing? p)
            (and (naming? p) (naming-alpha? p)))))

    (define (press-name c key)
      (let* ((p    (calc-prompt c))
             (verb (naming-verb p))
             (text (naming-text p)))
        (define (now text alpha?)
          (with-prompt c (make-naming verb text alpha?)))
        (cond ((not (naming-alpha? p))
               (case key
                 ((alpha) (now "" #t))
                 ((back)  (at-rest c (calc-machine c)))
                 (else c)))
              ((char? key) (now (add-char text key) #t))
              ((eq? key 'alpha) (finish-name c text))
              ((not (eq? key 'back)) c)
              ((string=? text "") (now "" #f))
              (else (now (drop-last text) #t)))))

    ;; The name is complete.  An empty one cancels XEQ, and tells ASN to
    ;; clear a key.
    (define (finish-name c text)
      (let ((name   (string->symbol (string-downcase text)))
            (empty? (string=? text ""))
            (verb   (naming-verb (calc-prompt c))))
        (cond ((and empty? (eq? verb 'xeq)) (at-rest c (calc-machine c)))
              (empty? (with-prompt c (make-assigning #f)))
              ((eq? verb 'xeq) (press-function c name))
              ((or (calc-function c name) (find-asking name))
               (with-prompt c (make-assigning name)))
              (else (with-message c "NONEXISTENT")))))

    ;; Give the whole name at once, for the terminal and the menu.
    (define (calc-answer-name c text)
      (try c (lambda (c) (finish-name c text))))

    ;; Run a function by name, whatever is going on.
    (define (calc-run c name)
      (try (clear-message c)
           (lambda (c) (press-function (finish-entry c) name))))

    ;;; --- USER mode ---------------------------------------------------

    ;; The function you put on this key, or #f.
    (define (calc-assigned c key)
      (let ((found (assv key (setup-assignments (calc-setup c)))))
        (and found (cdr found))))

    (define (press-assign c key)
      (cond ((eq? key 'back) (at-rest c (calc-machine c)))
            ((memv key '(user alpha prgm catalog)) c)
            (else
             (assign (at-rest c (calc-machine c))
                     key
                     (assigning-name (calc-prompt c))))))

    (define (assign c key name)
      (let* ((setup (calc-setup c))
             (rest  (remove-key key (setup-assignments setup))))
        (with-setup c (make-setup (setup-added setup)
                                  (setup-user? setup)
                                  (if name
                                      (cons (cons key name) rest)
                                      rest)))))

    (define (toggle-user c)
      (let ((setup (calc-setup c)))
        (with-setup c (make-setup (setup-added setup)
                                  (not (setup-user? setup))
                                  (setup-assignments setup)))))

    ;;; --- ALPHA mode --------------------------------------------------

    ;; Writing in the ALPHA register.  The first letter replaces what was
    ;; there before.
    (define-record-type writing
      (make-writing fresh?)
      writing?
      (fresh? writing-fresh?))

    (define (press-text c key)
      (let* ((m    (calc-machine c))
             (text (machine-alpha m)))
        (define (now text)
          (next c (with-alpha m text) #f (make-writing #f) #f))
        (cond ((char? key)
               (now (if (writing-fresh? (calc-prompt c))
                        (string key)
                        (add-char text key))))
              ((eq? key 'alpha) (at-rest c m))
              ((eq? key 'clx) (now ""))
              ((and (eq? key 'back) (not (string=? text "")))
               (now (drop-last text)))
              (else c))))

    ;;; --- Pressing a key ----------------------------------------------

    (define (with-message c text)
      (next c (calc-machine c) #f #f text))

    (define (digit-key? key)
      (and (char? key) (char<=? #\0 key #\9)))

    (define (calc-key? c key)
      (or (digit-key? key)
          (and (memv key '(#\. eex back xeq asn user alpha)) #t)
          (and (find-asking key) #t)
          (and (calc-function c key) #t)))

    (define (press-key c key)
      (let ((waiting (calc-prompt c)))
        (cond ((prompt? waiting)    (press-answer c key))
              ((naming? waiting)    (press-name c key))
              ((assigning? waiting) (press-assign c key))
              ((writing? waiting)   (press-text c key))
              ((eq? key 'user)      (toggle-user c))
              ((and (calc-user? c) (calc-assigned c key))
               => (lambda (name) (press-function (finish-entry c) name)))
              (else (press-own-key c key)))))

    ;; What the key does when nothing changes its meaning.
    (define (press-own-key c key)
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
            ((memq key '(xeq asn))
             (with-prompt (finish-entry c) (make-naming key "" #f)))
            ((eq? key 'alpha)
             (with-prompt (finish-entry c) (make-writing #t)))
            (else (press-function (finish-entry c) key))))

    ;; Take a step.  If it fails, keep the old machine and show why.
    (define (try c step)
      (guard (e ((hp-error? e) (with-message c (hp-error-message e))))
        (step c)))

    ;; Remove an error, or a notice such as YES, from the display.
    (define (clear-message c)
      (next c (with-notice (calc-machine c) #f)
            (calc-entry c) (calc-prompt c) #f))

    ;; Any key clears a message.  The back key does only that.
    (define (calc-press c key)
      (let ((clear (clear-message c)))
        (if (and (eq? key 'back)
                 (or (calc-message c) (machine-notice (calc-machine c))))
            clear
            (try clear (lambda (c) (press-key c key))))))

    ;; Finish a number without pressing a function.  The next digit
    ;; starts a new number.
    (define (calc-end-entry c)
      (try c finish-entry))

    ;; Enter a whole number at once, for the terminal.  Unlike typing on
    ;; the keypad, extra digits are rounded instead of ignored.
    (define (calc-enter-number c text)
      (try (clear-message c)
           (lambda (c)
             (let ((m (calc-machine (finish-entry c))))
               (at-rest c (with-stack m (stack-push (machine-stack m)
                                                    (string->hp text))))))))

    ;;; --- What to show ------------------------------------------------

    (define (waiting->string p m)
      (cond ((prompt? p) (prompt->string p))
            ((naming? p)
             (string-append (if (eq? (naming-verb p) 'xeq) "XEQ " "ASN ")
                            (if (naming-alpha? p)
                                (last-part (naming-text p))
                                "_")
                            "_"))
            ((assigning? p)
             (if (assigning-name p)
                 (string-append
                  "ASN "
                  (last-part (string-upcase
                              (symbol->string (assigning-name p))))
                  " _")
                 "ASN _"))
            (else (string-append (last-part (machine-alpha m)) "_"))))

    ;; The end of a long text, which is where you are typing.
    (define (last-part text)
      (let ((size (string-length text)))
        (substring text (max 0 (- size 12)) size)))

    (define (calc-display c)
      (let ((m (calc-machine c)))
        (cond ((calc-message c))
              ((calc-prompt c) => (lambda (p) (waiting->string p m)))
              ((calc-entry c)
               => (lambda (entry) (show-typed m (entry->string entry))))
              ((machine-notice m))
              (else (show-number m (stack-x (machine-stack m)))))))))
