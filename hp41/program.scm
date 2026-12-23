;;;; hp41/program.scm -- programs as data
;;;; hp41c-scheme v1.1.0 -- made by Claude AI
;;;
;;; A program is a vector of steps.  Because it is data, we can show it,
;;; edit it, save it and run it one step at a time.  This library does
;;; everything but the running, which is in (hp41 calc).

(define-library (hp41 program)

  (export number-step text-step call-step ask-step jump-step control-step
          step-kind step-name step-argument step->string
          control-name?
          new-memory memory-line memory-returns memory-state
          memory-editing? with-line with-returns with-state with-editing
          memory-program program-name program-names
          find-program find-label go-to-program
          return-point return-to
          insert-step delete-step
          add-program new-program remove-program
          read-programs program->lines memory->text
          label-word->target
          memory-programs add-unnamed
          step->data data->step)

  (import (scheme base)
          (hp41 number)
          (hp41 functions)
          (hp41 words))

  (begin

    ;;; --- Steps -------------------------------------------------------

    ;; kind      name          argument
    ;; number    text typed    its value
    ;; text      the text      #f
    ;; call      sin           #f
    ;; ask       sto           register number or stack letter
    ;; lbl, gto, xeq   the same again   label number or program name
    ;; control   rtn stop pse prompt    #f
    (define-record-type step
      (make-step kind name argument)
      step?
      (kind     step-kind)
      (name     step-name)
      (argument step-argument))

    (define (number-step text) (make-step 'number text (string->hp text)))
    (define (text-step text) (make-step 'text text #f))
    (define (call-step name) (make-step 'call name #f))
    (define (ask-step name place) (make-step 'ask name place))
    (define (jump-step kind target) (make-step kind kind target))
    (define (control-step name) (make-step 'control name #f))

    (define (control-name? name)
      (memq name '(rtn stop pse prompt)))

    ;; A step as you would write it in a file: "sto 05", "lbl cube".
    (define (step->string step)
      (let ((name     (step-name step))
            (argument (step-argument step)))
        (case (step-kind step)
          ((number) name)
          ((text)   (string-append "\"" name "\""))
          ((call control) (symbol->string name))
          (else
           (string-append
            (symbol->string name)
            " "
            (if (symbol? argument)
                (symbol->string argument)
                (two-digits argument
                            (if (eq? (step-kind step) 'ask)
                                (asking-width (find-asking name))
                                2))))))))

    (define (two-digits n width)
      (let ((text (number->string n)))
        (if (< (string-length text) width)
            (string-append "0" text)
            text)))

    ;;; --- Program memory ----------------------------------------------

    (define-record-type memory
      (make-memory programs current line returns state editing?)
      memory?
      (programs memory-programs)        ; a list of programs
      (current  memory-current)         ; which one we are in: 0, 1, ...
      (line     memory-line)            ; the last step done; 0 is the top
      (returns  memory-returns)         ; where RTN goes: (program . line)s
      (state    memory-state)           ; stopped, running or paused
      (editing? memory-editing?))       ; is PRGM mode on?

    (define new-memory
      (make-memory (list (vector)) 0 0 '() 'stopped #f))

    (define (with-line m line)
      (make-memory (memory-programs m) (memory-current m) line
                   (memory-returns m) (memory-state m) (memory-editing? m)))
    (define (with-returns m returns)
      (make-memory (memory-programs m) (memory-current m) (memory-line m)
                   returns (memory-state m) (memory-editing? m)))
    (define (with-state m state)
      (make-memory (memory-programs m) (memory-current m) (memory-line m)
                   (memory-returns m) state (memory-editing? m)))
    (define (with-editing m editing?)
      (make-memory (memory-programs m) (memory-current m) (memory-line m)
                   (memory-returns m) (memory-state m) editing?))

    ;; Changing a program stops whatever was running.
    (define (with-programs m programs current line)
      (make-memory programs current line '() 'stopped (memory-editing? m)))

    (define (go-to-program m index line)
      (make-memory (memory-programs m) index line
                   (memory-returns m) (memory-state m) (memory-editing? m)))

    ;; Where a program that calls another one must come back to.
    (define (return-point m)
      (cons (memory-current m) (memory-line m)))
    (define (return-to m point)
      (go-to-program m (car point) (cdr point)))

    (define (memory-program m)
      (list-ref (memory-programs m) (memory-current m)))

    ;;; --- Looking for things ------------------------------------------

    ;; A program is named by the label on its first line, or not at all.
    (define (program-name program)
      (and (> (vector-length program) 0)
           (let ((first (vector-ref program 0)))
             (and (eq? (step-kind first) 'lbl)
                  (symbol? (step-argument first))
                  (step-argument first)))))

    (define (program-names m)
      (let loop ((programs (memory-programs m)))
        (cond ((null? programs) '())
              ((program-name (car programs))
               => (lambda (name) (cons name (loop (cdr programs)))))
              (else (loop (cdr programs))))))

    ;; The number of the program with this name, or #f.
    (define (find-program m name)
      (let loop ((programs (memory-programs m)) (index 0))
        (cond ((null? programs) #f)
              ((eq? (program-name (car programs)) name) index)
              (else (loop (cdr programs) (+ index 1))))))

    ;; The line of LBL number.  Look from this line to the end, then
    ;; from the top, as the real one does.  Returns #f if there is none.
    (define (find-label program number line)
      (let ((size (vector-length program)))
        (let loop ((i line) (left size))
          (if (zero? left)
              #f
              (let* ((i    (modulo i size))
                     (step (vector-ref program i)))
                (if (and (eq? (step-kind step) 'lbl)
                         (eqv? (step-argument step) number))
                    (+ i 1)
                    (loop (+ i 1) (- left 1))))))))

    ;;; --- Editing -----------------------------------------------------

    (define (replace-at items index item)
      (if (zero? index)
          (cons item (cdr items))
          (cons (car items) (replace-at (cdr items) (- index 1) item))))

    (define (with-program m program line)
      (with-programs m
                     (replace-at (memory-programs m) (memory-current m)
                                 program)
                     (memory-current m)
                     line))

    ;; Put a step after the current line.  A program's name has to stay
    ;; on the first line.
    (define (insert-step m step)
      (let* ((program (memory-program m))
             (name    (program-name program))
             (naming? (and (eq? (step-kind step) 'lbl)
                           (symbol? (step-argument step))))
             (line    (if name (max 1 (memory-line m)) (memory-line m))))
        (when (and naming? (or name (> line 0)))
          (fail "NAME GOES ON LINE 1"))
        (when (and naming? (find-program m (step-argument step)))
          (fail "NAME IS IN USE"))
        (with-program m
                      (vector-append (vector-copy program 0 line)
                                     (vector step)
                                     (vector-copy program line))
                      (+ line 1))))

    ;; Take out the current line.
    (define (delete-step m)
      (let ((program (memory-program m))
            (line    (memory-line m)))
        (if (or (zero? line) (> line (vector-length program)))
            m
            (with-program m
                          (vector-append (vector-copy program 0 (- line 1))
                                         (vector-copy program line))
                          (- line 1)))))

    ;; Add a program, or replace the one with the same name.
    (define (add-program m program)
      (let ((index    (find-program m (program-name program)))
            (programs (memory-programs m))
            (current  (memory-current m)))
        (if index
            (with-programs m (replace-at programs index program) current
                           (if (= index current) 0 (memory-line m)))
            (with-programs m (append programs (list program)) current
                           (memory-line m)))))

    ;; Add a program without a name, and go to it.
    (define (add-unnamed m program)
      (let ((m (new-program m)))
        (with-program m program 0)))

    ;; GTO . . starts a new, empty program.
    (define (new-program m)
      (let ((programs (remove-empty (memory-programs m))))
        (with-programs m (append programs (list (vector)))
                       (length programs) 0)))

    (define (remove-empty programs)
      (cond ((null? programs) '())
            ((zero? (vector-length (car programs)))
             (remove-empty (cdr programs)))
            (else (cons (car programs) (remove-empty (cdr programs))))))

    (define (remove-program m name)
      (let loop ((programs (memory-programs m)) (kept '()))
        (cond ((null? programs)
               (with-programs m
                              (if (null? kept)
                                  (list (vector))
                                  (reverse kept))
                              0 0))
              ((eq? (program-name (car programs)) name)
               (loop (cdr programs) kept))
              (else (loop (cdr programs) (cons (car programs) kept))))))

    ;;; --- Programs as text --------------------------------------------

    (define (program->lines program)
      (append (map step->string (vector->list program)) '("end")))

    ;; Every program that has a name, ready to save in a file.
    (define (memory->text m)
      (let loop ((programs (memory-programs m)) (text ""))
        (cond ((null? programs) text)
              ((not (program-name (car programs)))
               (loop (cdr programs) text))
              (else
               (let ((lines (program->lines (car programs))))
                 (loop (cdr programs)
                       (string-append text (join-lines lines) "\n")))))))

    ;; The first line and the last stand at the edge, the rest are
    ;; indented.
    (define (join-lines lines)
      (let loop ((rest (cdr lines)) (text (string-append (car lines) "\n")))
        (if (null? (cdr rest))
            (string-append text (car rest) "\n")
            (loop (cdr rest)
                  (string-append text "  " (car rest) "\n")))))

    ;;; --- Programs as lists, for remembering ----------------------------

    ;; (number "1.5"), (text "Hi"), (call sin), (ask sto 5), (gto 1)
    (define (step->data step)
      (let ((kind (step-kind step)))
        (case kind
          ((lbl gto xeq) (list kind (step-argument step)))
          ((ask) (list kind (step-name step) (step-argument step)))
          (else  (list kind (step-name step))))))

    ;; Raises an error for anything that is not a good step.
    (define (data->step data)
      (define (bad) (error "not a program step" data))
      (define (check good? step) (if good? (step) (bad)))
      (let ((kind  (car data))
            (value (cadr data)))
        (case kind
          ((number)  (check (and (string? value) (number-word? value))
                            (lambda () (number-step value))))
          ((text)    (check (string? value) (lambda () (text-step value))))
          ((call)    (check (or (builtin-function value)
                                (find-question value))
                            (lambda () (call-step value))))
          ((control) (check (control-name? value)
                            (lambda () (control-step value))))
          ((lbl gto xeq)
           (check (or (symbol? value)
                      (and (exact-integer? value) (<= 0 value 99)))
                  (lambda () (jump-step kind value))))
          ((ask)
           (let ((asking (find-asking value))
                 (place  (list-ref data 2)))
             (check (and asking (good-place? asking place))
                    (lambda () (ask-step value place)))))
          (else (bad)))))

    (define (good-place? asking place)
      (argument-word->place asking
                            (cond ((symbol? place) (symbol->string place))
                                  ((exact-integer? place)
                                   (number->string place))
                                  (else ""))))

    ;;; --- Text to programs --------------------------------------------

    ;; "5" or "05" -> 5, "cube" -> cube
    (define (label-word->target word)
      (or (and (<= 1 (string-length word) 2)
               (all-digits? word)
               (string->number word))
          (word->name word)))

    (define (all-digits? word)
      (let loop ((chars (string->list word)))
        (or (null? chars)
            (and (char<=? #\0 (car chars) #\9)
                 (loop (cdr chars))))))

    ;; Read "lbl NAME ... end" again and again.  known? tells whether a
    ;; function outside these words exists, and check-name raises an
    ;; error for a name that can't be used.
    (define (read-programs words known? check-name)
      (let ((names (label-names words)))
        (define (known-here? name)
          (or (memq name names) (known? name)))
        (let loop ((words words) (programs '()))
          (cond ((null? words) (reverse programs))
                ((not (word-is? (car words) 'lbl))
                 (error "expected lbl but found" (car words)))
                ((null? (cdr words))
                 (error "lbl needs a name"))
                (else
                 (let ((name (cadr words)))
                   (when (number-word? name)
                     (error "a number cannot be a name" name))
                   (check-name (word->name name))
                   (call-with-body
                    (cddr words) name known-here?
                    (lambda (steps rest)
                      (let ((program
                             (list->vector
                              (cons (jump-step 'lbl (word->name name))
                                    steps))))
                        (check-labels program name)
                        (loop rest (cons program programs)))))))))))

    (define (word-is? word name)
      (eq? (word->name word) name))

    ;; All the names after lbl, so that programs can use each other in
    ;; any order.
    (define (label-names words)
      (cond ((or (null? words) (null? (cdr words))) '())
            ((and (word-is? (car words) 'lbl)
                  (not (number-word? (cadr words))))
             (cons (word->name (cadr words)) (label-names (cddr words))))
            (else (label-names (cdr words)))))

    ;; Read steps up to "end".  Calls receive with them and the words
    ;; that are left.
    (define (call-with-body words name known? receive)
      (let loop ((words words) (steps '()))
        (cond ((or (null? words)
                   (and (word-is? (car words) 'lbl)
                        (pair? (cdr words))
                        (not (number-word? (cadr words)))))
               (error "missing end after lbl" name))
              ((word-is? (car words) 'end)
               (receive (reverse steps) (cdr words)))
              (else
               (call-with-step words known?
                 (lambda (step rest)
                   (loop rest (cons step steps))))))))

    ;; Read one step, which may take more than one word.
    (define (call-with-step words known? receive)
      (let* ((word (car words))
             (rest (cdr words))
             (name (word->name word)))
        (cond ((quoted-text word)
               => (lambda (text) (receive (text-step text) rest)))
              ((eq? name 'r/s) (receive (control-step 'stop) rest))
              ((control-name? name) (receive (control-step name) rest))
              ((memq name '(lbl gto xeq))
               (when (null? rest)
                 (error "needs a label after it" name))
               (let ((target (label-word->target (car rest))))
                 (receive (target-step name target known?) (cdr rest))))
              ((or (builtin-function name) (find-question name))
               (receive (call-step name) rest))
              ((find-asking name)
               (call-with-asking name rest receive))
              ((number-word? word) (receive (number-step word) rest))
              ((known? name) (receive (jump-step 'xeq name) rest))
              (else (error "unknown word" word)))))

    (define (target-step kind target known?)
      (cond ((integer? target) (jump-step kind target))
            ;; "xeq sin" is just sin.
            ((and (eq? kind 'xeq)
                  (or (builtin-function target) (find-question target)))
             (call-step target))
            ((known? target) (jump-step kind target))
            (else (error "unknown word" target))))

    ;; sto 05, or sto + 05.
    (define (call-with-asking name words receive)
      (if (or (null? words) (word-is? (car words) 'end))
          (error "needs a number after it" name)
          (let* ((next     (symbol->string (word->name (car words))))
                 (combined (combine-names name (string->symbol next))))
            (if combined
                (call-with-asking combined (cdr words) receive)
                (let ((place (argument-word->place (find-asking name)
                                                   next)))
                  (unless place
                    (error "cannot use this word after" name (car words)))
                  (receive (ask-step name place) (cdr words)))))))

    ;; Every gto 05 needs its lbl 05.
    (define (check-labels program name)
      (vector-for-each
       (lambda (step)
         (when (and (memq (step-kind step) '(gto xeq))
                    (integer? (step-argument step))
                    (not (find-label program (step-argument step) 0)))
           (error (string-append "no lbl for " (step->string step) " in")
                  name)))
       program))))
