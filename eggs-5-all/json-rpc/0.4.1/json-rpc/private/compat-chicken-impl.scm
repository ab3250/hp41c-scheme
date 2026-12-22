(define scheme->json-string
  (make-parameter (lambda (scm)
                    (call-with-output-string
                     (lambda (p) (json-write scm p))))))
