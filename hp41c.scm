;;;; hp41c.scm -- the finished program (make program, make executable)
;;;; hp41c-scheme v1.2.0 -- made by Claude AI
;;;
;;; Starts the window, or with --terminal the terminal version.

(import (scheme base)
        (scheme process-context)
        (hp41 terminal)
        (hp41 window))

(define (without word words)
  (cond ((null? words) '())
        ((string=? (car words) word) (without word (cdr words)))
        (else (cons (car words) (without word (cdr words))))))

(let ((arguments (cdr (command-line))))
  (if (member "--terminal" arguments)
      (run-terminal (without "--terminal" arguments))
      (run-window arguments)))
