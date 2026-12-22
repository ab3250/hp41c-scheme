(define-library (nitrate complex)
  (import (scheme base) (scheme complex) (nitrate))
  (export =eps~ rect~ polar~)
  (include "complex.scm"))