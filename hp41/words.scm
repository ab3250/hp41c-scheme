;;;; hp41/words.scm -- splitting text into words
;;;; hp41c-scheme v0.7.0 -- made by Claude AI
;;;
;;; Shared by the terminal and the function files.

(define-library (hp41 words)

  (export split-words number-word? word->name error->string)

  (import (scheme base)
          (scheme char)
          (scheme write)
          (hp41 number))

  (begin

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

    ;; string->hp raises an error for 9999999999e99, but it is still a
    ;; number, and the calculator will report the problem itself.
    (define (number-word? word)
      (guard (e ((hp-error? e) #t))
        (and (string->hp word) #t)))

    ;; "Cube" -> cube
    (define (word->name word)
      (string->symbol (string-downcase word)))

    ;; What went wrong, as one line: "unbound variable: nosuch"
    (define (error->string e)
      (let ((port (open-output-string)))
        (display (error-object-message e) port)
        (let loop ((things (error-object-irritants e)) (mark ": "))
          (unless (null? things)
            (display mark port)
            (display (car things) port)
            (loop (cdr things) " ")))
        (get-output-string port)))))
