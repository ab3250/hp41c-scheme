(define-library (nitrate test)
  (import (scheme base) (scheme process-context) (scheme write) (srfi 225) (nitrate))
  (cond-expand
    ((and (not skint)
          (or (library (scheme complex)) full-numeric-tower))
     (import (scheme complex) (nitrate complex)))
    (else))
  (cond-expand
    ((not (or tr7 skint)) (import (nitrate rational)))
    (else))
  (export run-tests)
  (include "kiss-test.scm")
  (include "test.scm")
  (cond-expand
    ((and (not skint)
          (or (library (scheme complex)) full-numeric-tower))
     (include "complex-tests.scm"))
    (else (begin (define (run-complex-tests)
                   (display "Skipped complex number tests: not supported\n")))))
  (cond-expand
    ((not (or tr7 skint))
     (include "rational-tests.scm"))
    (else (begin (define (run-rational-tests)
                   (display "Skipped rational number tests: not supported\n"))))))