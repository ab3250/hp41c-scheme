;;;; hp41/words.scm -- splitting text into words
;;;; hp41c-scheme v1.2.0 -- made by Claude AI
;;;
;;; Shared by the terminal and the function files.

(define-library (hp41 words)

  (export hp->text pasted-number
          split-words quoted-text number-word? word->name error->string)

  (import (scheme base)
          (scheme char)
          (scheme write)
          (hp41 number)
          (hp41 display))

  (begin

    ;; "3  4 +" -> ("3" "4" "+")
    ;; A word that starts with a quote goes on to the next quote, spaces
    ;; and all.  Anywhere else, # starts a comment.
    (define (split-words text)
      (let ((end (string-length text)))
        (define (at i) (string-ref text i))
        ;; The first place from i on where stop? is true, or the end.
        (define (find i stop?)
          (if (or (= i end) (stop? (at i))) i (find (+ i 1) stop?)))
        (define (quote-mark? c) (char=? c #\"))
        (define (word-end? c) (or (char-whitespace? c) (char=? c #\#)))
        (let loop ((i 0) (words '()))
          (define (take-to stop)
            (loop stop (cons (substring text i stop) words)))
          (cond ((or (= i end) (char=? (at i) #\#)) (reverse words))
                ((char-whitespace? (at i)) (loop (+ i 1) words))
                ((quote-mark? (at i))
                 (take-to (min end (+ 1 (find (+ i 1) quote-mark?)))))
                (else (take-to (find i word-end?)))))))

    ;; "\"Hello\"" -> "Hello", or #f if it is not in quotes
    (define (quoted-text word)
      (let ((last (- (string-length word) 1)))
        (and (> last 0)
             (char=? (string-ref word 0) #\")
             (char=? (string-ref word last) #\")
             (substring word 1 last))))

    ;; string->hp raises an error for 9999999999e99, but it is still a
    ;; number, and the calculator will report the problem itself.
    (define (number-word? word)
      (guard (e ((hp-error? e) #t))
        (and (string->hp word) #t)))

    ;; A number for another program: every digit and no commas.  Other
    ;; programs write 1.5e-20 without a space.
    (define (hp->text x)
      (string-append-map (lambda (c) (if (char=? c #\space) "" (string c)))
                         (hp->display x 'all 0)))

    ;; Find the number in text copied from somewhere: " $1,234.50 " is
    ;; 1234.50.  Returns #f if it is anything else.
    (define (pasted-number text)
      (let ((plain (string-append-map
                    (lambda (c)
                      (if (or (char-whitespace? c) (memv c '(#\, #\$)))
                          ""
                          (string c)))
                    text)))
        (and (number-word? plain) plain)))

    (define (string-append-map f text)
      (apply string-append (map f (string->list text))))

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
