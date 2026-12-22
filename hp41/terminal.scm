;;;; hp41/terminal.scm -- use the calculator from a terminal
;;;; hp41c-scheme v0.5.0 -- made by Claude AI
;;;
;;; You type words separated by spaces, such as "3 4 +".  This library
;;; turns each word into key presses.

(define-library (hp41 terminal)

  (export press-line run-terminal)

  (import (scheme base)
          (scheme char)
          (scheme write)
          (hp41 stack)
          (hp41 words)
          (hp41 display)
          (hp41 calc)
          (hp41 loader))

  (begin

    ;;; --- Words -> keys -----------------------------------------------

    ;; Type a number the way you would on the keyboard, where the minus
    ;; sign comes after the digits: "-2e-5" is 2 CHS EEX 5 CHS.
    (define (number->keys text)
      (let loop ((chars (string->list text)) (minus? #f) (keys '()))
        (define (finish-part)
          (if minus? (cons 'chs keys) keys))
        (if (null? chars)
            (reverse (finish-part))
            (case (char-downcase (car chars))
              ((#\-) (loop (cdr chars) #t keys))
              ((#\+) (loop (cdr chars) minus? keys))
              ((#\e) (loop (cdr chars) #f (cons 'eex (finish-part))))
              (else  (loop (cdr chars) minus? (cons (car chars) keys)))))))

    ;; A key's name wins, so "-" is subtract.  Then try a number.
    (define (press-word c word)
      (let ((name (word->name word)))
        (cond ((calc-key? c name) (calc-press c name))
              ((number-word? word)
               (calc-end-entry
                (press-keys (calc-end-entry c) (number->keys word))))
              (else (calc-press c name)))))       ; NONEXISTENT

    (define (press-keys c keys)
      (if (null? keys)
          c
          (press-keys (calc-press c (car keys)) (cdr keys))))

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
      (let ((s (calc-stack c)))
        (say "  T  " (hp->display (stack-t s)))
        (say "  Z  " (hp->display (stack-z s)))
        (say "  Y  " (hp->display (stack-y s)))
        (say "  X  " (calc-display c))))

    (define (help c)
      (say "Type numbers and functions separated by spaces: 3 4 + 2 *")
      (say "An empty line is ENTER.  Functions:")
      (for-each (lambda (name) (display " ") (display name)) (calc-function-names c))
      (newline)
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
      (say "HP-41C style calculator, v0.5.0.  Type help or quit.")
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
