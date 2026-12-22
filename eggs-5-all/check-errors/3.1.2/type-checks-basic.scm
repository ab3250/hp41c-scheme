;;;; type-checks-basic.scm  -*- Scheme -*-
;;;; Kon Lovett, Jun '18

(module type-checks-basic

(;export
  define-check-type
  define-check+error-type
  check-defined-value
  check-bound-value
  check-minimum-argument-count check-argument-count)

(import (chicken base))			; for `include'

(import (chicken syntax) (chicken fixnum))

(include "type-checks-basic.impl.scm")

) ;module type-checks-basic
