(cond-expand
  (chicken
    (import test
            (scheme base)
            (only (scheme char) string-downcase)
            (srfi 113)
            (srfi 128))))

(include "comparators-shim.scm")
(include "sets-test.scm")
