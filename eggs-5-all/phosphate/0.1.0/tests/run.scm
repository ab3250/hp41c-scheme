(cond-expand
  (chicken-5 (import r7rs (srfi 64))
             (load "../lib/phosphate/test/basic.sld")
             (load "../lib/phosphate/test/RFC8259.sld")
             (load "../lib/phosphate/test/examples.sld")
             (load "../lib/phosphate/test.sld")
             (test-runner-current (test-runner-create)))
  (else))

(import (scheme base) (phosphate test))

(run-tests)

