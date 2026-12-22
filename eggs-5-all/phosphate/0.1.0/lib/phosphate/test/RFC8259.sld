(define-library (phosphate test RFC8259)
  (import (scheme base) (srfi 64) (scheme write)
          (phosphate) (phosphate RFC8259))
  (cond-expand
   (chicken-5 (import utf8) (import (chicken condition)))
   (else))
  (export test-RFC8259-JSON)
  (include "RFC8259.scm"))