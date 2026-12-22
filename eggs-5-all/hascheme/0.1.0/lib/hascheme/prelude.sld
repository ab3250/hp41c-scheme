(define-library (hascheme prelude)
  (import (scheme base) (scheme lazy))
  (export hs:lambda hs:define)
  (begin
    (define-syntax hs:lambda
      (syntax-rules ()
        ((_ formal body ...)
         (lambda formal (delay-force (let ()
                                       (seq body ...)))))))
    (define-syntax hs:define
      (syntax-rules ()
        ((_ (name . formals) body ...)
         (define name (hs:lambda formals body ...)))
        ((_ name body) (define name body))))))