;;;; hp41/terminal.scm -- use the calculator from a terminal
;;;; hp41c-scheme v0.7.0 -- made by Claude AI
;;;
;;; You type words separated by spaces, such as "3 4 +".  Each word is
;;; a key or a whole number.

(define-library (hp41 terminal)

  (export press-line run-terminal)

  (import (scheme base)
          (scheme char)
          (scheme write)
          (hp41 words)
          (hp41 machine)
          (hp41 calc)
          (hp41 loader))

  (begin

    ;;; --- Words -------------------------------------------------------

    ;; A key's name wins, so "-" is subtract.  Then try a number.
    (define (press-word c word)
      (let ((name (word->name word)))
        (cond ((calc-asking? c) (press-answer c name))
              ((calc-key? c name) (calc-press c name))
              ((number-word? word)
               (calc-enter-number c word))
              (else (calc-press c name)))))       ; NONEXISTENT

    ;; The word after STO and friends: an operator, as in "sto + 5", or
    ;; the answer itself.
    (define (press-answer c name)
      (if (memq name '(+ - * /))
          (calc-press c name)
          (calc-answer c (symbol->string name))))

    ;; Run every word on the line.  Stop at an error, so that later
    ;; words do not go on with the wrong numbers.
    (define (press-line c line)
      (let loop ((c c) (words (split-words line)))
        (if (null? words)
            (calc-end-entry c)
            (let ((next (press-word c (car words))))
              (if (calc-message next)
                  next
                  (loop next (cdr words)))))))

    ;;; --- The loop ----------------------------------------------------

    (define (say . things)
      (for-each display things)
      (newline))

    (define (show c)
      (let ((m (calc-machine c)))
        (say "  T  " (show-number m (machine-ref m 't)))
        (say "  Z  " (show-number m (machine-ref m 'z)))
        (say "  Y  " (show-number m (machine-ref m 'y)))
        (say "  X  " (calc-display c))))

    (define (help c)
      (say "Type numbers and functions separated by spaces: 3 4 + 2 *")
      (say "An empty line is ENTER.  Functions:")
      (for-each (lambda (name) (display " ") (display name))
                (calc-function-names c))
      (newline)
      (say "Memory: 5 sto 1, rcl 1, sto + 1.  Display: fix 2, sci 4, all.")
      (say "Also: back, help, quit, load FILE"))

    (define (command? words name)
      (string=? (string-downcase (car words)) name))

    ;; Load files one after another.  A file with a mistake in it is
    ;; reported and skipped, and the calculator carries on without it.
    (define (load-files c files)
      (if (null? files)
          c
          (load-files (load-file c (car files)) (cdr files))))

    (define (load-file c file)
      (guard (e ((error-object? e)
                 (say "Could not load " file ": " (error->string e))
                 c))
        (let ((loaded (load-functions c file)))
          (say "Loaded " file)
          loaded)))

    ;; files: names of function files to load before starting
    (define (run-terminal files)
      (say "HP-41C style calculator, v0.7.0.  Type help or quit.")
      (let loop ((c (load-files new-calc files)))
        (show c)
        (display "> ")
        (flush-output-port)
        (let ((line (read-line)))
          (if (eof-object? line)
              (newline)
              (let ((words (split-words line)))
                (cond ((null? words) (loop (calc-press c 'enter)))
                      ((command? words "quit") (say "Bye."))
                      ((command? words "help") (help c) (loop c))
                      ((command? words "load")
                       (loop (load-files c (cdr words))))
                      (else (loop (press-line c line)))))))))))
