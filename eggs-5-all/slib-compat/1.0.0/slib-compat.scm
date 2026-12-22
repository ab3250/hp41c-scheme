;;;; slib-compat.scm  -*- scheme -*-
;;;; Kon Lovett, Apr '20

(import (only (chicken base) let-values identity))
(import (only (chicken port) call-with-input-string call-with-output-string))
(import (only (chicken pretty-print) pretty-print))
(import (only (srfi 1) every last-pair))

(define mod modulo)

(define (cleanup-handlers!) (begin))

(define (find-if . args)
  (import (only (srfi 1) find))
  (apply find args) )

(define (remove-if . args)
  (import (only (srfi 1) remove))
  (apply remove args) )


(define (last lst n)
  (define (nthcdr n lst)
    (cond ((zero? n) lst)
          ((null? lst) (##sys#signal-hook #:bounds-error 'nthcdr "index exceeds length" n))
          (else (nthcdr (- n 1) (cdr lst)))) )
  (nthcdr (- (length lst) n) lst))

;;@ FORCE-OUTPUT flushes any pending output on optional arg output port
;;; use this definition if your system doesn't have such a procedure.
(define (force-output . args)
  (import (only (chicken base) flush-output))
  (flush-output (if (pair? args) (car args) (current-output-port))))

(define (software-type)
  (import (only (chicken platform) software-type))
  (let ((softtype (software-type)))
    (case softtype
      ((windows) 'ms-dos)
      (else softtype)) ) )

(define output-port-width)
(define output-port-height)
(let ()
  (cond-expand
    ;terminal-size: "On Windows, this procedure always raises an exception."
    (windows
      (define (port-size port) (values 0 0)) )
    (else
      (define (port-size port)
        (import (only (chicken port) terminal-size terminal-port?))
        (if (terminal-port? port) (terminal-size port) (values 0 0)) ) ) )
  (set! output-port-width (lambda (port)
    (let-values (((h w) (port-size port)))
      (if (zero? w) 80 w))))
  (set! output-port-height (lambda (port)
    (let-values (((h w) (port-size port)))
      (if (zero? h) 25 h)))) )

(define provided?
  (let ((+numeric+ '(inexact bignum))
        (+builtins+ '()) )
    (lambda (x)
      (import (only (chicken keyword) string->keyword))
      (import (only (chicken platform) features))
      (let ((kwd (string->keyword (symbol->string x)))
            (fs (features)) )
        (cond ((memq kwd fs))
              ((and (memq x +numeric+) (memq #:full-numeric-tower fs)))
              ((memq x +builtins+))
              (else #f) ) ) ) ) )

(define (require x)
  ;(print "SLIB require " #\' x)
  (begin) )

(define (require-if p x)
  ;(print "SLIB require-if " #\' p " " x)
  (begin) )

(define (nconc . args)
  (import (only (srfi 1) concatenate!))
  (concatenate! args) )

(define (print-call-stack out)
  (import (only (chicken base) print-call-chain))
  (print-call-chain out) )

(define (slib:warn . args)
  (import (only (chicken base) current-error-port))
  (let ((cep (current-error-port)))
    (if (provided? 'trace) (print-call-stack cep))
    (display "Warn: " cep)
    (for-each (lambda (x) (display #\space cep) (write x cep)) args) ) )

(define slib:error)
(let ()
  (import (only (chicken base) error))
  (let ((error error))
    (set! slib:error (lambda args
      (import (only (chicken base) current-error-port))
      (if (provided? 'trace) (print-call-stack (current-error-port)))
      (apply error args))) ) )

(define slib:tab #\tab)
(define slib:form-feed #\page)

(define (math:error . args) (apply slib:error 'math: args))
(define (math:warn . args) (apply slib:warn 'math: args))
(define (math:exit b) (cleanup-handlers!) (slib:error "error in math system"))
