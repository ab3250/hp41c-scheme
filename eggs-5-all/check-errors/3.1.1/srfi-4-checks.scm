;;;; srfi-4-checks.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Dec '09

(module srfi-4-checks

(;export
  check-s8vector
  check-u8vector
  check-s16vector
  check-u16vector
  check-s32vector
  check-u32vector
  check-s64vector
  check-u64vector
  check-f32vector
  check-f64vector)

(import (chicken base))			; for `include'

(include "srfi-4-checks.impl.scm")

) ;module srfi-4-checks
