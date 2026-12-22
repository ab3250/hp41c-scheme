;;;; srfi-4-errors.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Dec '09

(module srfi-4-errors

(;export
  error-s8vector
  error-u8vector
  error-s16vector
  error-u16vector
  error-s32vector
  error-u32vector
  error-s64vector
  error-u64vector
  error-f32vector
  error-f64vector)

(import (chicken base))			; for `include'

(include "srfi-4-errors.impl.scm")

) ;module srfi-4-errors
