(define-library (hascheme eager)
  (import (scheme base) (scheme lazy) (scheme case-lambda)
          (hascheme prelude))
  (export define-wrappers-from-strict
          define-wrappers-for-lazy
          define-binary-wrapper
          ! seq let*! let*-seq)
  (begin
    (define ! force)
    (define-syntax define-wrappers-from-strict
      (syntax-rules ()
        ((_ ((wrapper formals ...) name) rest ...)
         (begin
           (hs:define (wrapper formals ...)
                      (name (force formals) ...))
           (define-wrappers-from-strict rest ...)))
        ((_ (wrapper name) rest ...)
         (begin
           (hs:define wrapper
                      (hs:lambda formal (apply name (map force formal))))
           (define-wrappers-from-strict rest ...)))
        ((_) (begin))))
    (define-syntax define-wrappers-for-lazy
      (syntax-rules ()
        ((_ ((wrapper formals ...) name) rest ...)
         (begin
           (hs:define (wrapper formals ...)
                      (name formals ...))
           (define-wrappers-for-lazy rest ...)))
        ((_ (wrapper name) rest ...)
         (begin (define wrapper (hs:lambda formal (apply name formal)))
                (define-wrappers-for-lazy rest ...)))
        ((_) (begin))))
    (define-syntax define-binary-wrapper
      (syntax-rules ()
        ((_ (wrapper name) rest ...)
         (begin
           (define wrapper
             (case-lambda
               ((x y) (delay-force (name (force x) (force y))))
               ((x y . z)
                (delay-force
                 (if (name (force x) (force y))
                     (apply wrapper y z)
                     #f)))))
           (define-binary-wrapper rest ...)))
        ((_) (begin))))
    (define seq
      (case-lambda
        ((x) x)
        ((x . y) (delay-force (begin (! x) (apply seq y))))))
    (define-syntax let*!
      (syntax-rules ()
        ((_ ((formal expr) ...) body ...)
         (let* ((formal (! expr)) ...) body ...))))
    (define-syntax let*-seq
      (syntax-rules ()
        ((_ ((formal expr) ...) body ...)
         (delay-force (let* ((formal (! expr)) ...)
                        body ...)))))))

