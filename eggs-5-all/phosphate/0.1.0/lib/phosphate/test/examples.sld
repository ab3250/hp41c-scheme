(define-library (phosphate test examples)
  (import (scheme base) (scheme write) (scheme char) (phosphate) (srfi 225) (srfi 64))
  (cond-expand
   (chicken-5 (import (chicken condition)))
   (else))
  (export test-simple-CSV test-simple-CSV-with-errors
          test-simple-CSV-with-limits)
  (include "examples.scm"))