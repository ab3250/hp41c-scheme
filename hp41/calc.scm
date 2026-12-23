;;;; hp41/calc.scm -- what each key does
;;;; hp41c-scheme v1.1.0 -- made by Claude AI
;;;
;;; The whole calculator is one value.  Pressing a key gives you the
;;; next calculator:
;;;
;;;     (calc-press calculator key) -> calculator
;;;
;;; There is no terminal or window code here.  The terminal program and
;;; the GTK window both just send keys and show calc-display.
;;;
;;; Keys are characters for digit entry (#\0 .. #\9 and #\.) and
;;; symbols for everything else (enter, chs, +, ...).
;;;
;;; Most keys end up as a step (see program.scm), which is given to
;;; `perform`.  In PRGM mode it is put in the program.  Otherwise it is
;;; done at once.

(define-library (hp41 calc)

  (export new-calc calc?
          calc-press calc-end-entry calc-run
          calc-enter-number calc-enter-text calc-answer calc-answer-name
          calc-machine calc-stack calc-display calc-message
          calc-entering? calc-asking? calc-wants-letter?
          calc-wants-text? calc-wants-name? calc-wants-label?
          calc-wants-key? calc-verb
          calc-user? calc-assigned
          calc-key? calc-function calc-function-names calc-added-names
          calc-add-function calc-can-add?
          calc-add-programs calc-programs-text calc-program-lines
          calc-editing? calc-line-text
          calc-running? calc-paused? calc-tick calc-resume calc-stop
          calc-beep? calc-clear-beep
          calc-memory calc-assignments calc-add-program calc-rebuild)

  (import (scheme base)
          (scheme char)
          (hp41 number)
          (hp41 stack)
          (hp41 machine)
          (hp41 functions)
          (hp41 entry)
          (hp41 program))

  (begin

    ;;; --- The calculator ----------------------------------------------

    (define-record-type calc
      (make-calc machine memory entry prompt message setup)
      calc?
      (machine calc-machine)
      (memory  calc-memory)             ; programs, and where we are
      (entry   calc-entry)              ; the number being typed, or #f
      (prompt  calc-prompt)             ; what we are waiting for, or #f
      (message calc-message)            ; an error to show, or #f
      (setup   calc-setup))

    ;; How you have arranged your calculator.  No key press can lose it.
    (define-record-type setup
      (make-setup added user? assignments)
      setup?
      (added       setup-added)         ; functions from Scheme files
      (user?       setup-user?)         ; is USER mode on?
      (assignments setup-assignments))  ; (key . function name) pairs

    (define new-calc
      (make-calc new-machine new-memory #f #f #f (make-setup '() #f '())))

    (define (calc-stack c) (machine-stack (calc-machine c)))
    (define (calc-added c) (setup-added (calc-setup c)))
    (define (calc-user? c) (setup-user? (calc-setup c)))
    (define (calc-editing? c) (memory-editing? (calc-memory c)))

    ;; The calculator after a key.  At most one of entry, prompt and
    ;; message is in use.
    (define (next c machine entry prompt message)
      (make-calc machine (calc-memory c) entry prompt message
                 (calc-setup c)))

    (define (with-setup c setup)
      (make-calc (calc-machine c) (calc-memory c) (calc-entry c)
                 (calc-prompt c) (calc-message c) setup))

    (define (with-memory c memory)
      (make-calc (calc-machine c) memory (calc-entry c)
                 (calc-prompt c) (calc-message c) (calc-setup c)))

    ;; Nothing going on: just show X.
    (define (at-rest c machine)
      (next c machine #f #f #f))

    (define (rest c)
      (at-rest c (calc-machine c)))

    (define (with-prompt c p)
      (next c (calc-machine c) #f p #f))

    (define (with-message c text)
      (next c (calc-machine c) #f #f text))

    (define (calc-entering? c)
      (and (calc-entry c) #t))

    ;;; --- Typing a number ---------------------------------------------

    ;; The first key of a number lifts the stack.  After that, X always
    ;; holds the value typed so far, so functions can simply use it.
    ;; In PRGM mode the stack is left alone.
    (define (press-entry-key c edit)
      (let* ((typing? (calc-entry c))
             (entry   (edit (or typing? blank-entry))))
        (if (calc-editing? c)
            (next c (calc-machine c) entry #f #f)
            (let ((stack (if typing?
                             (calc-stack c)
                             (stack-push (calc-stack c) (exact->hp 0)))))
              (if entry
                  (next c
                        (with-stack (calc-machine c)
                                    (stack-set-x stack
                                                 (entry->hp-so-far entry)))
                        entry #f #f)
                  (at-rest c (with-stack (calc-machine c)
                                         (stack-clear-x stack))))))))

    ;; Stop typing.  The value is already in X, so there is only the
    ;; range left to check: entry->hp raises an error if it is too big.
    ;; In PRGM mode the number becomes a step.
    (define (finish-entry c)
      (let ((entry (calc-entry c)))
        (cond ((not entry) c)
              ((calc-editing? c)
               (perform (rest c) (number-step (entry->text entry))))
              (else
               (entry->hp entry)
               (rest c)))))

    ;;; --- Your own functions ------------------------------------------

    ;; The procedure from machine to machine with this name, or #f.
    ;; Built-in ones come first.
    (define (calc-function c name)
      (or (builtin-function name)
          (let ((found (assq name (calc-added c))))
            (and found (cdr found)))))

    (define (find-own-program c name)
      (find-program (calc-memory c) name))

    ;; Functions from Scheme files, then programs.  Oldest first.
    (define (calc-added-names c)
      (append (reverse (map car (calc-added c)))
              (program-names (calc-memory c))))

    (define (calc-function-names c)
      (append builtin-names '(rtn stop pse prompt) (calc-added-names c)))

    ;; Can this name be run, with XEQ or from a key?
    (define (known? c name)
      (or (calc-function c name)
          (find-question name)
          (find-asking name)
          (control-name? name)
          (find-own-program c name)))

    ;; Your functions may replace each other, but not these.
    (define reserved
      '(eex back load save list help quit lbl gto end rtn stop pse prompt
        xeq asn clp user alpha prgm catalog sst bst r/s))

    (define (calc-can-add? name)
      (not (or (memq name builtin-names) (memq name reserved))))

    (define (check-name name)
      (unless (calc-can-add? name)
        (error "name is built in" name)))

    ;; A calculator with one more function.  Anything else of yours with
    ;; the same name is dropped, so you can edit a file and load it
    ;; again.
    (define (calc-add-function c name procedure)
      (check-name name)
      (let ((c (if (find-own-program c name)
                   (with-memory c (remove-program (calc-memory c) name))
                   c)))
        (with-added c (cons (cons name procedure)
                            (remove-key name (calc-added c))))))

    (define (with-added c added)
      (with-setup c (make-setup added
                                (calc-user? c)
                                (setup-assignments (calc-setup c)))))

    ;; A table of pairs without the one for this key.
    (define (remove-key key table)
      (cond ((null? table) '())
            ((eqv? (car (car table)) key) (cdr table))
            (else (cons (car table) (remove-key key (cdr table))))))

    ;; Add the programs in a list of words.
    (define (calc-add-programs c words)
      (let loop ((c c)
                 (programs (read-programs words
                                          (lambda (name) (known? c name))
                                          check-name)))
        (if (null? programs)
            c
            (loop (calc-add-program c (car programs)) (cdr programs)))))

    ;; Add one program that has a name.
    (define (calc-add-program c program)
      (let ((name (program-name program)))
        (check-name name)
        (with-memory (with-added c (remove-key name (calc-added c)))
                     (add-program (calc-memory c) program))))

    ;; The same functions, with everything else as it was remembered.
    (define (calc-rebuild c machine memory user? assignments)
      (make-calc machine memory #f #f #f
                 (make-setup (calc-added c) user? assignments)))

    (define (calc-assignments c) (setup-assignments (calc-setup c)))

    ;; All your programs, ready to save in a file.
    (define (calc-programs-text c)
      (memory->text (calc-memory c)))

    ;; One program as a list of lines, or #f.
    (define (calc-program-lines c name)
      (let ((index (find-own-program c name)))
        (and index
             (program->lines
              (memory-program (go-to-program (calc-memory c) index 0))))))

    ;;; --- Doing a step ------------------------------------------------

    (define (perform c step)
      (if (calc-editing? c)
          (with-memory (rest c) (insert-step (calc-memory c) step))
          (do-now c step)))

    ;; Do one step from the keyboard.
    (define (do-now c step)
      (let ((target (step-argument step)))
        (case (step-kind step)
          ((lbl) (rest c))
          ((gto) (forget-returns (jump c target)))
          ((xeq) (if (program-target? c target)
                     (start (jump (forget-returns c) target))
                     (show-answer c (step-result c step))))
          ((control)
           (case (step-name step)
             ((stop) (start (rest c)))  ; R/S: run from here
             ((rtn)  (forget-returns (go-to-line c 0)))
             ((prompt) (show-alpha c))
             (else (rest c))))
          (else (show-answer c (step-result c step))))))

    ;; What a step that isn't a jump does: a pair of the answer (yes, no
    ;; or none) and the next machine.
    (define (step-result c step)
      (let ((m    (calc-machine c))
            (name (step-name step)))
        (define (plain m) (cons 'none m))
        (define (answered pair)
          (cons (if (car pair) 'yes 'no) (cdr pair)))
        (case (step-kind step)
          ((number)
           (plain (with-stack m (stack-push (machine-stack m)
                                            (step-argument step)))))
          ((text) (plain (with-alpha m name)))
          ((ask)
           (let* ((asking (find-asking name))
                  (result (run-asking asking m (step-argument step))))
             (if (asking-question? asking) (answered result) (plain result))))
          ((call)
           (let ((question (find-question name)))
             (if question
                 (answered (question m))
                 (plain ((builtin-function name) m)))))
          ;; A Scheme function.
          (else
           (let ((function (calc-function c (step-argument step))))
             (if function (plain (function m)) (fail "NONEXISTENT")))))))

    ;; From the keyboard, a question shows its answer.
    (define (show-answer c result)
      (let ((m (cdr result)))
        (at-rest c (case (car result)
                     ((yes) (with-notice m "YES"))
                     ((no)  (with-notice m "NO"))
                     (else m)))))

    (define (show-alpha c)
      (let ((m (calc-machine c)))
        (at-rest c (with-notice m (machine-alpha m)))))

    ;;; --- Moving about in programs ------------------------------------

    (define (go-to-line c line)
      (with-memory (rest c) (with-line (calc-memory c) line)))

    (define (forget-returns c)
      (with-memory c (with-returns (calc-memory c) '())))

    (define (program-target? c target)
      (or (integer? target) (find-own-program c target)))

    ;; Go to a label in this program, or to another program by name.
    (define (jump c target)
      (let* ((memory (calc-memory c))
             (index  (and (symbol? target) (find-program memory target)))
             (line   (and (integer? target)
                          (find-label (memory-program memory) target
                                      (memory-line memory)))))
        (cond (index (with-memory (rest c) (go-to-program memory index 0)))
              (line  (go-to-line c line))
              (else  (fail "NONEXISTENT")))))

    ;; The line you see in PRGM mode is the one after which the next
    ;; step goes in.
    (define (move-line c change)
      (let* ((memory (calc-memory c))
             (last   (+ 1 (vector-length (memory-program memory)))))
        (go-to-line c (modulo (+ (memory-line memory) change)
                              (+ last 1)))))

    ;;; --- Running -----------------------------------------------------

    (define (calc-state c) (memory-state (calc-memory c)))
    (define (calc-running? c) (not (eq? (calc-state c) 'stopped)))
    (define (calc-paused? c) (eq? (calc-state c) 'paused))

    (define (change-state c state)
      (with-memory c (with-state (calc-memory c) state)))
    (define (start c) (change-state c 'running))
    (define (calc-stop c) (change-state c 'stopped))
    (define (calc-resume c) (settle (start c)))

    ;; Run up to this many steps.  The window calls this again and again,
    ;; so that it can still draw and hear the keyboard in between.
    (define (calc-tick c count)
      (if (and (eq? (calc-state c) 'running) (> count 0))
          (calc-tick (run-step c) (- count 1))
          c))

    ;; Most programs are finished before you can blink, so give every
    ;; key press a head start.
    (define (settle c) (calc-tick c 500))

    ;; Do the step after the current line.  An error stops the program
    ;; at the line that caused it.
    (define (run-step c)
      (let* ((memory  (calc-memory c))
             (program (memory-program memory))
             (line    (memory-line memory)))
        (if (>= line (vector-length program))
            (return c)
            (let ((c (go-to-line c (+ line 1))))
              (guard (e ((hp-error? e)
                         (with-message (calc-stop c) (hp-error-message e))))
                (run-one c (vector-ref program line)))))))

    (define (run-one c step)
      (let ((target (step-argument step)))
        (case (step-kind step)
          ((lbl) c)
          ((gto) (jump c target))
          ((xeq) (if (program-target? c target)
                     (jump (remember-return c) target)
                     (go-on c (step-result c step))))
          ((control)
           (case (step-name step)
             ((rtn)    (return c))
             ((stop)   (calc-stop c))
             ((pse)    (change-state c 'paused))
             ((prompt) (calc-stop (show-alpha c)))))
          (else (go-on c (step-result c step))))))

    ;; "Do if true": after NO, skip the next step.
    (define (go-on c result)
      (let ((c (at-rest c (cdr result))))
        (if (eq? (car result) 'no)
            (go-to-line c (+ 1 (memory-line (calc-memory c))))
            c)))

    (define (remember-return c)
      (let ((memory (calc-memory c)))
        ;; A program that keeps calling itself has to end somewhere.
        (when (> (length (memory-returns memory)) 1000)
          (fail "TOO MANY XEQ"))
        (with-memory c (with-returns memory
                                     (cons (return-point memory)
                                           (memory-returns memory))))))

    ;; RTN or END: go back to whoever called, or stop at the top.
    (define (return c)
      (let* ((memory  (calc-memory c))
             (returns (memory-returns memory)))
        (if (null? returns)
            (calc-stop (go-to-line c 0))
            (with-memory c (return-to (with-returns memory (cdr returns))
                                      (car returns))))))

    ;; SST outside PRGM mode: do one step, then stop again.
    (define (single-step c)
      (let ((after (run-step (start (rest c)))))
        (calc-stop after)))

    ;;; --- Asking for a number -----------------------------------------

    ;; STO is not finished until you say where.  A prompt remembers what
    ;; you have answered so far.
    (define-record-type prompt
      (make-prompt name digits letter?)
      prompt?
      (name    prompt-name)
      (digits  prompt-digits)           ; "0" while waiting for the 5
      (letter? prompt-letter?))         ; was "." pressed, for STO . Y ?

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
                     ((string=? digits "") (rest c))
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

    ;; We have the whole answer, so the step is complete.
    (define (answer c place)
      (perform c (ask-step (prompt-name (calc-prompt c)) place)))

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
        (string-append (capitals (prompt-name p))
                       " "
                       (if (prompt-letter? p)
                           "ST _"
                           (string-append (prompt-digits p)
                                          (make-string blanks #\_))))))

    (define (capitals name)
      (string-upcase (symbol->string name)))

    ;;; --- Asking for a name or a label: XEQ, GTO, LBL, ASN, CLP -------

    ;; XEQ ALPHA c u b e ALPHA runs cube, and XEQ 0 5 runs label 05.
    (define-record-type naming
      (make-naming verb text alpha?)
      naming?
      (verb   naming-verb)              ; xeq, gto, lbl, asn or clp
      (text   naming-text)              ; "CUB" so far
      (alpha? naming-alpha?))           ; has ALPHA been pressed?

    (define naming-verbs '(xeq gto lbl asn clp))

    ;; ASN has its name and waits for the key to put it on.
    (define-record-type assigning
      (make-assigning name)
      assigning?
      (name assigning-name))            ; #f clears the key

    (define (calc-wants-name? c) (naming? (calc-prompt c)))
    (define (calc-wants-key? c) (assigning? (calc-prompt c)))

    ;; Which of xeq, gto, lbl, asn and clp is asking, or #f.
    (define (calc-verb c)
      (let ((p (calc-prompt c)))
        (and (naming? p) (naming-verb p))))

    ;; May the answer be digits, as in GTO 05?
    (define (calc-wants-label? c)
      (let ((p (calc-prompt c)))
        (and (naming? p)
             (not (naming-alpha? p))
             (memq (naming-verb p) '(xeq gto lbl))
             #t)))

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
        (cond ((naming-alpha? p)
               (cond ((char? key) (now (add-char text key) #t))
                     ((eq? key 'alpha) (finish-name c text))
                     ((not (eq? key 'back)) c)
                     ((string=? text "") (now "" #f))
                     (else (now (drop-last text) #t))))
              ((eq? key 'back)
               (if (string=? text "") (rest c) (now (drop-last text) #f)))
              ((and (eq? key 'alpha) (string=? text "")) (now "" #t))
              ((not (calc-wants-label? c)) c)
              ((digit-key? key)
               (let ((text (add-char text key)))
                 (if (complete-label? text)
                     (finish-name c text)
                     (now text #f))))
              ((not (and (eqv? key #\.) (eq? verb 'gto))) c)
              ((string=? text "") (now "." #f))
              ((string=? text ".") (finish-name c ".."))
              (else c))))

    ;; "05", or ".012" for GTO . 0 1 2
    (define (complete-label? text)
      (= (string-length text)
         (if (char=? (string-ref text 0) #\.) 4 2)))

    ;; The name or label is complete.  An empty one cancels, except that
    ;; it tells ASN to clear a key.
    (define (finish-name c text)
      (let ((verb   (naming-verb (calc-prompt c)))
            (target (label-word->target text)))
        (cond ((and (string=? text "") (eq? verb 'asn))
               (with-prompt c (make-assigning #f)))
              ((string=? text "") (rest c))
              ((and (integer? target) (memq verb '(xeq gto lbl)))
               (perform c (jump-step verb target)))
              (else
               (case verb
                 ((xeq) (press-function c target))
                 ((gto) (finish-gto c text target))
                 ((lbl) (finish-lbl c target))
                 ((asn) (if (known? c target)
                            (with-prompt c (make-assigning target))
                            (fail "NONEXISTENT")))
                 (else  (if (find-own-program c target)
                            (with-memory (rest c)
                                         (remove-program (calc-memory c)
                                                         target))
                            (fail "NONEXISTENT"))))))))

    ;; GTO . . starts a new program, and GTO . 0 1 2 goes to line 12.
    ;; Both work at once, even in PRGM mode.
    (define (finish-gto c text target)
      (cond ((string=? text "..")
             (with-memory (rest c) (new-program (calc-memory c))))
            ((char=? (string-ref text 0) #\.)
             (let* ((line (string->number (substring text 1)))
                    (last (vector-length (memory-program (calc-memory c)))))
               (if line
                   (go-to-line c (min (exact line) (+ last 1)))
                   (fail "NONEXISTENT"))))
            ((find-own-program c target)
             (perform c (jump-step 'gto target)))
            (else (fail "NONEXISTENT"))))

    (define (finish-lbl c target)
      (cond ((not (calc-can-add? target)) (fail "NAME IS BUILT IN"))
            ((calc-function c target)     (fail "NAME IS IN USE"))
            (else (perform c (jump-step 'lbl target)))))

    ;; Give the whole name at once, for the terminal and the menu.
    (define (calc-answer-name c text)
      (try c (lambda (c) (finish-name c text))))

    ;;; --- USER mode ---------------------------------------------------

    ;; The function you put on this key, or #f.
    (define (calc-assigned c key)
      (let ((found (assv key (setup-assignments (calc-setup c)))))
        (and found (cdr found))))

    (define (press-assign c key)
      (cond ((eq? key 'back) (rest c))
            ((memv key '(user alpha prgm catalog)) c)
            (else
             (assign (rest c) key (assigning-name (calc-prompt c))))))

    (define (assign c key name)
      (let* ((setup (calc-setup c))
             (table (remove-key key (setup-assignments setup))))
        (with-setup c (make-setup (setup-added setup)
                                  (setup-user? setup)
                                  (if name
                                      (cons (cons key name) table)
                                      table)))))

    (define (toggle-user c)
      (let ((setup (calc-setup c)))
        (with-setup c (make-setup (setup-added setup)
                                  (not (setup-user? setup))
                                  (setup-assignments setup)))))

    ;;; --- ALPHA mode --------------------------------------------------

    ;; Writing text.  The first letter replaces what was there before.
    ;; Normally the ALPHA register follows along as you type.  In PRGM
    ;; mode the text becomes a step when you are done.
    (define-record-type writing
      (make-writing text fresh?)
      writing?
      (text   writing-text)
      (fresh? writing-fresh?))

    (define (start-writing c)
      (with-prompt c (make-writing (if (calc-editing? c)
                                       ""
                                       (machine-alpha (calc-machine c)))
                                   #t)))

    (define (press-text c key)
      (let* ((p    (calc-prompt c))
             (text (writing-text p)))
        (define (now text)
          (let* ((m    (calc-machine c))
                 (m    (if (calc-editing? c) m (with-alpha m text)))
                 (text (if (calc-editing? c) text (machine-alpha m))))
            (next c m #f (make-writing text #f) #f)))
        (cond ((char? key)
               (now (if (writing-fresh? p) (string key) (add-char text key))))
              ((eq? key 'clx) (now ""))
              ((and (eq? key 'back) (not (string=? text "")))
               (now (drop-last text)))
              ((not (eq? key 'alpha)) c)
              ((and (calc-editing? c) (not (string=? text "")))
               (perform (rest c) (text-step text)))
              (else (rest c)))))

    ;;; --- Pressing a key ----------------------------------------------

    (define (digit-key? key)
      (and (char? key) (char<=? #\0 key #\9)))

    ;; Keys that are not functions but do something.
    (define special-keys
      (append '(#\. eex back user alpha prgm sst bst r/s) naming-verbs))

    (define (calc-key? c key)
      (or (digit-key? key)
          (and (memv key special-keys) #t)
          (and (symbol? key) (known? c key) #t)))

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
            ;; on X, or on the program.
            ((and (eq? key 'chs) (calc-entry c))
             (press-entry-key c type-chs))
            ((and (eq? key 'back) (calc-entry c))
             (press-entry-key c type-back))
            ((eq? key 'back)
             (if (calc-editing? c)
                 (with-memory (rest c) (delete-step (calc-memory c)))
                 (press-function c 'clx)))
            (else (press-command (finish-entry c) key))))

    (define (press-command c key)
      (case key
        ((alpha) (start-writing c))
        ((prgm)
         (with-memory (rest c)
                      (with-editing (calc-memory c)
                                    (not (calc-editing? c)))))
        ((sst) (if (calc-editing? c) (move-line c 1) (single-step c)))
        ((bst) (move-line c -1))
        (else (press-function c key))))

    ;; Run a function by name, or put it in the program.
    (define (press-function c name)
      (cond ((find-asking name)
             (with-prompt c (make-prompt name "" #f)))
            ((memq name naming-verbs)
             (with-prompt c (make-naming name "" #f)))
            ((eq? name 'r/s) (perform c (control-step 'stop)))
            ((control-name? name) (perform c (control-step name)))
            ((or (builtin-function name) (find-question name))
             (perform c (call-step name)))
            ((known? c name) (perform c (jump-step 'xeq name)))
            (else (with-message c "NONEXISTENT"))))

    ;; Take a step.  If it fails, keep the old machine and show why.  If
    ;; it started a program, give that a head start.
    (define (try c step)
      (settle
       (guard (e ((hp-error? e) (with-message c (hp-error-message e))))
         (step c))))

    ;; Remove an error, or a notice such as YES, from the display.
    (define (clear-message c)
      (next c (with-notice (calc-machine c) #f)
            (calc-entry c) (calc-prompt c) #f))

    ;; Any key clears a message.  The back key does only that.  While a
    ;; program runs, only R/S does anything.
    (define (calc-press c key)
      (cond ((calc-running? c) (if (eq? key 'r/s) (calc-stop c) c))
            ((and (eq? key 'back)
                  (or (calc-message c) (machine-notice (calc-machine c))))
             (clear-message c))
            (else (try (clear-message c)
                       (lambda (c) (press-key c key))))))

    ;; Finish a number without pressing a function.  The next digit
    ;; starts a new number.
    (define (calc-end-entry c)
      (try c finish-entry))

    ;; These do a whole thing at once, for the terminal and the menu.
    ;; Unlike typing on the keypad, a long number is rounded.
    (define (calc-enter-number c text)
      (enter c (lambda () (number-step text))))
    (define (calc-enter-text c text)
      (enter c (lambda () (text-step text))))
    (define (enter c make)
      (try (clear-message c)
           (lambda (c) (perform (rest (finish-entry c)) (make)))))
    (define (calc-run c name)
      (try (clear-message c)
           (lambda (c) (press-function (finish-entry c) name))))

    ;; BEEP is up to the terminal or the window.
    (define (calc-beep? c) (machine-beep? (calc-machine c)))
    (define (calc-clear-beep c)
      (next c (with-beep (calc-machine c) #f)
            (calc-entry c) (calc-prompt c) (calc-message c)))

    ;;; --- What to show ------------------------------------------------

    (define (calc-display c)
      (let ((m (calc-machine c)))
        (cond ((calc-message c))
              ((calc-prompt c) => waiting->string)
              ((and (calc-entry c) (calc-editing? c))
               (string-append
                (line-number (+ 1 (memory-line (calc-memory c))))
                (entry->string (calc-entry c)) "_"))
              ((calc-entry c)
               => (lambda (entry) (show-typed m (entry->string entry))))
              ((calc-editing? c) (calc-line-text c 0))
              ((machine-notice m))
              ((eq? (calc-state c) 'running) "RUNNING")
              (else (show-number m (stack-x (machine-stack m)))))))

    ;; A line of the program, counting from the current one: "03 STO 05".
    ;; Returns "" if there is no such line.
    (define (calc-line-text c offset)
      (let* ((memory  (calc-memory c))
             (program (memory-program memory))
             (size    (vector-length program))
             (line    (+ (memory-line memory) offset)))
        (cond ((or (< line 0) (> line (+ size 1))) "")
              ((zero? line)
               (string-append (line-number 0)
                              (if (program-name program) "TOP" "NEW PROGRAM")))
              ((> line size) (string-append (line-number line) "END"))
              (else
               (let ((step (vector-ref program (- line 1))))
                 (string-append (line-number line)
                                (if (eq? (step-kind step) 'text)
                                    (step->string step)
                                    (string-upcase (step->string step)))))))))

    (define (line-number line)
      (string-append (if (< line 10) "0" "") (number->string line) " "))

    (define (waiting->string p)
      (cond ((prompt? p) (prompt->string p))
            ((naming? p)
             (string-append (capitals (naming-verb p)) " "
                            (last-part (naming-text p))
                            (naming-blanks p)))
            ((assigning? p)
             (if (assigning-name p)
                 (string-append "ASN "
                                (last-part (capitals (assigning-name p)))
                                " _")
                 "ASN _"))
            (else (string-append (last-part (writing-text p)) "_"))))

    (define (naming-blanks p)
      (let ((size (string-length (naming-text p))))
        (cond ((naming-alpha? p) "_")
              ((and (> size 0) (char=? (string-ref (naming-text p) 0) #\.))
               (make-string (- 4 size) #\_))
              (else (make-string (- 2 size) #\_)))))

    ;; The end of a long text, which is where you are typing.
    (define (last-part text)
      (let ((size (string-length text)))
        (substring text (max 0 (- size 12)) size)))))
