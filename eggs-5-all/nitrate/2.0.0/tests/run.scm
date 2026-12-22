(cond-expand
  (chicken-5 (import r7rs)
             (load "../lib/nitrate/test.sld"))
  (else))

(import (scheme base) (nitrate test))
(run-tests)
