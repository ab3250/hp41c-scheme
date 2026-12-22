;;;; hp41/terminal.scm -- use the calculator from a terminal
;;;; hp41c-scheme v0.3.0 -- made by Claude AI
;;;
;;; You type words separated by spaces, such as "3 4 +".  This library
;;; turns each word into key presses.

(define-library (hp41 terminal)

  (export press-line run-terminal)

  (import (scheme base)
          (scheme char)
          (scheme write)
          (hp41 number)
          (hp41 stack)
          (hp41 display)
          (hp41 calc))

  (begin

    ;;; --- Words -> keys -----------------------------------------------

    ;; "3  4 +" -> ("3" "4" "+")
    (define (split-words text)
      (let loop ((chars (string->list text)) (word '()) (words '()))
        (define (finish)
          (if (null? word)
              words
              (cons (list->string (reverse word)) words)))
        (cond ((null? chars) (reverse (finish)))
              ((char-whitespace? (car chars))
               (loop (cdr chars) '() (finish)))
              (else
               (loop (cdr chars) (cons (car chars) word) words)))))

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
      (let ((name (string->symbol (string-downcase word))))
        (cond ((calc-key? name) (calc-press c name))
              ((number-word? word)
               (calc-end-entry
                (press-keys (calc-end-entry c) (number->keys word))))
              (else (calc-press c name)))))       ; NONEXISTENT

    ;; string->hp raises an error for 9999999999e99, but it is still a
    ;; number, and the calculator will report the problem itself.
    (define (number-word? word)
      (guard (e ((hp-error? e) #t))
        (and (string->hp word) #t)))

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

    (define (help)
      (say "Type numbers and functions separated by spaces: 3 4 + 2 *")
      (say "An empty line is ENTER.  Functions:")
      (for-each (lambda (name) (display " ") (display name)) function-names)
      (newline)
      (say "Also: back, help, quit"))

    (define (run-terminal)
      (say "HP-41C style calculator, v0.3.0.  Type help or quit.")
      (let loop ((c new-calc))
        (show c)
        (display "> ")
        (flush-output-port)
        (let ((line (read-line)))
          (if (eof-object? line)
              (newline)
              (let ((words (split-words (string-downcase line))))
                (cond ((null? words) (loop (calc-press c 'enter)))
                      ((equal? words '("quit")) (say "Bye."))
                      ((equal? words '("help")) (help) (loop c))
                      (else (loop (press-line c line)))))))))))
