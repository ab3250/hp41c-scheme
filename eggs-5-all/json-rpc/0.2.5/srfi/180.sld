(define-library (srfi 180)

  (export json-number-of-character-limit
          json-nesting-depth-limit
          json-null?
          json-error?
          json-error-reason
          json-fold
          json-generator
          json-read
          json-lines-read
          json-sequence-read
          json-accumulator
          json-write)

  (import (scheme base)
          (scheme inexact)
          (scheme case-lambda)
          (scheme char)
          (scheme write))

  (cond-expand ((library (srfi 60))
                (import (only (srfi 60) arithmetic-shift bitwise-ior)))
               ((library (srfi 151))
                (import (only (srfi 151) arithmetic-shift bitwise-ior)))
               ;; Gambit already includes them in its std lib
               (gambit))

  (include "180/body.scm"))
