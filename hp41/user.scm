;;;; hp41/user.scm -- functions written in Scheme
;;;; hp41c-scheme v0.5.0 -- made by Claude AI
;;;
;;; A Scheme file imports this library and adds functions with it:
;;;
;;;     (add-one-number 'cube (lambda (x) (* x x x)))
;;;
;;; Your procedure gets and returns ordinary Scheme numbers.  They are
;;; turned into calculator numbers, rounded to ten digits, for you.

(define-library (hp41 user)

  (export add-one-number add-two-number add-constant add-stack-function
          fail                                  ; (fail "DATA ERROR")
          take-added-functions)                 ; for the loader

  (import (scheme base)
          (scheme inexact)
          (hp41 number)
          (hp41 stack)
          (hp41 words))

  (begin

    ;; Functions added by the file being loaded: (name . procedure).
    ;; This is the only thing in the calculator that changes in place.
    ;; Loading a Scheme file just runs it, so it needs somewhere to
    ;; leave its results.  The loader collects them straight away.
    (define added '())

    (define (take-added-functions)
      (let ((result (reverse added)))
        (set! added '())
        result))

    (define (add name procedure)
      (unless (symbol? name)
        (error "a function name must be a symbol, like 'cube" name))
      (let ((name (word->name (symbol->string name))))
        (set! added
              (cons (cons name (explain-errors name procedure)) added))))

    ;; Turn a mistake in your code, such as an unbound variable, into a
    ;; message on the display instead of a crash.
    (define (explain-errors name procedure)
      (lambda (s)
        (guard (e ((error-object? e)
                   (fail (string-append (symbol->string name) ": "
                                        (error->string e)))))
          (procedure s))))

    ;; Scheme's sin, sqrt and so on may return a float, a complex
    ;; number, infinity or "not a number".
    (define (result->hp value)
      (cond ((or (not (number? value)) (not (real? value)) (nan? value))
             (fail "DATA ERROR"))
            ((infinite? value) (fail "OUT OF RANGE"))
            (else (exact->hp (exact value)))))

    (define (add-one-number name procedure)
      (add name
           (lambda (s)
             (stack-apply-1
              s
              (lambda (x) (result->hp (procedure (hp->exact x))))))))

    ;; The procedure gets y first, then x.
    (define (add-two-number name procedure)
      (add name
           (lambda (s)
             (stack-apply-2
              s
              (lambda (y x)
                (result->hp (procedure (hp->exact y) (hp->exact x))))))))

    (define (add-constant name value)
      (let ((number (result->hp value)))
        (add name (lambda (s) (stack-push s number)))))

    ;; For anything else: the procedure gets the whole stack and must
    ;; return a new one.  Import (hp41 stack) and (hp41 number) to use it.
    (define (add-stack-function name procedure)
      (add name
           (lambda (s)
             (let ((result (procedure s)))
               (if (stack? result)
                   result
                   (error "did not return a stack"))))))))
