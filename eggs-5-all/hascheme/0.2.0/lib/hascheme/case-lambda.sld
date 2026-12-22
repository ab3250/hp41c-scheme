(define-library (hascheme case-lambda)
  (import (scheme base) (hascheme eager)
          (hascheme implementation-support)
          (prefix (scheme case-lambda) r7rs:))
  (export case-lambda)
  (begin
    (define-syntax case-lambda
      (syntax-rules ()
        ((_ (clause body ...) ...)
         (r7rs:case-lambda (clause (delay-force (let () body ...))) ...))))))