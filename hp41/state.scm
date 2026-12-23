;;;; hp41/state.scm -- a whole calculator as a list, and back
;;;; hp41c-scheme v1.2.0 -- made by Claude AI
;;;
;;; The list is only data.  Reading it back runs nothing, and anything
;;; that makes no sense in it raises an error.

(define-library (hp41 state)

  (export calc->data data->calc)

  (import (scheme base)
          (hp41 number)
          (hp41 stack)
          (hp41 machine)
          (hp41 program)
          (hp41 calc))

  (begin

    ;;; --- Calculator -> list ------------------------------------------

    ;; base is the calculator you get from the function files alone.
    ;; Programs that are still the same as there are left out, so that
    ;; when you change a file, the new version counts.
    (define (calc->data c base)
      (let ((m (calc-machine c)))
        (list 'hp41c-state
              '(version 1)
              (cons 'stack (stack->data (machine-stack m)))
              (cons 'registers (registers->data m))
              (cons 'flags (flags->data m))
              (list 'format (machine-style m) (machine-digits m))
              (list 'alpha (machine-alpha m))
              (list 'user (calc-user? c))
              (cons 'keys (map (lambda (pair) (list (car pair) (cdr pair)))
                               (calc-assignments c)))
              (cons 'programs (programs->data c base))
              (cons 'place (place->data (calc-memory c))))))

    (define (stack->data s)
      (append (map hp->string
                   (list (stack-x s) (stack-y s) (stack-z s) (stack-t s)
                         (stack-last-x s)))
              (list (stack-lift? s))))

    ;; Only the registers that hold something.
    (define (registers->data m)
      (let loop ((place (- register-count 1)) (found '()))
        (cond ((negative? place) found)
              ((hp-zero? (machine-ref m place)) (loop (- place 1) found))
              (else (loop (- place 1)
                          (cons (list place (hp->string (machine-ref m place)))
                                found))))))

    ;; The numbers of the flags that are set.
    (define (flags->data m)
      (let loop ((number (- flag-count 1)) (found '()))
        (cond ((negative? number) found)
              ((machine-flag? m number)
               (loop (- number 1) (cons number found)))
              (else (loop (- number 1) found)))))

    (define (program->data program)
      (map step->data (vector->list program)))

    (define (programs->data c base)
      (let ((old (map program->data (memory-programs (calc-memory base)))))
        (let loop ((programs (memory-programs (calc-memory c))))
          (if (null? programs)
              '()
              (let ((data (program->data (car programs))))
                (if (or (null? data) (member data old))
                    (loop (cdr programs))
                    (cons data (loop (cdr programs)))))))))

    ;; Which program you were in, and the line.
    (define (place->data memory)
      (list (program-name (memory-program memory)) (memory-line memory)))

    ;;; --- List -> calculator ------------------------------------------

    (define (data->calc data base)
      (define (field name)
        (let ((found (assq name (cdr data))))
          (if found (cdr found) (error "missing" name))))
      (unless (and (pair? data) (eq? (car data) 'hp41c-state)
                   (equal? (field 'version) '(1)))
        (error "not something this version can read"))
      (let* ((c (data->programs (field 'programs) base))
             (m (data->machine field)))
        (calc-rebuild c
                      m
                      (go-to-place (calc-memory c) (field 'place))
                      (and (car (field 'user)) #t)
                      (map (lambda (pair) (cons (check-key (car pair))
                                                (check-symbol (cadr pair))))
                           (field 'keys)))))

    (define (check-key key)
      (if (char? key) key (check-symbol key)))

    (define (check-symbol thing)
      (if (symbol? thing) thing (error "not a name" thing)))

    (define (data->number text)
      (or (string->hp text) (error "not a number" text)))

    (define (data->machine field)
      (let* ((stack  (field 'stack))
             (number (lambda (i) (data->number (list-ref stack i))))
             (m (with-stack new-machine
                            (make-stack (number 0) (number 1) (number 2)
                                        (number 3) (number 4)
                                        (and (list-ref stack 5) #t))))
             (m (data->registers m (field 'registers)))
             (m (data->flags m (field 'flags)))
             (style  (car (field 'format)))
             (digits (cadr (field 'format))))
        (unless (and (memq style '(fix sci eng all))
                     (memv digits '(0 1 2 3 4 5 6 7 8 9)))
          (error "not a display format" style digits))
        (with-alpha (with-format m style digits)
                    (string-copy (car (field 'alpha))))))

    (define (data->registers m registers)
      (if (null? registers)
          m
          (data->registers
           (machine-store m
                          (check-range (car (car registers)) register-count)
                          (data->number (cadr (car registers))))
           (cdr registers))))

    ;; Flags 28 and 29 are set to begin with, so clear every flag first.
    (define (data->flags m flags)
      (let loop ((m m) (number 0))
        (if (= number flag-count)
            m
            (loop (set-flag m number (and (memv number flags) #t))
                  (+ number 1)))))

    (define (check-range n limit)
      (if (and (exact-integer? n) (< -1 n limit))
          n
          (error "number out of range" n)))

    ;; Add the remembered programs to the ones from the function files.
    (define (data->programs programs base)
      (let loop ((c base) (programs programs))
        (if (null? programs)
            c
            (let ((program (list->vector (map data->step (car programs)))))
              (loop (if (program-name program)
                        (calc-add-program c program)
                        (calc-rebuild c (calc-machine c)
                                      (add-unnamed (calc-memory c) program)
                                      (calc-user? c) (calc-assignments c)))
                    (cdr programs))))))

    ;; Go back to where you were.  If that program is gone, stay put.
    (define (go-to-place memory place)
      (let* ((name  (car place))
             (index (and name (find-program memory name)))
             (memory (if index (go-to-program memory index 0) memory))
             (size  (vector-length (memory-program memory))))
        (if (and (exact-integer? (cadr place)) (<= 0 (cadr place) (+ size 1)))
            (with-line memory (cadr place))
            memory)))))
