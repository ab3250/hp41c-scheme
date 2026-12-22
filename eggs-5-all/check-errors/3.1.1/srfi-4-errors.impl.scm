;;;; srfi-4-errors.impl.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(import scheme
  (srfi 4)
  (only type-errors-basic define-error-type))

(define-error-type s8vector)
(define-error-type u8vector)
(define-error-type s16vector)
(define-error-type u16vector)
(define-error-type s32vector)
(define-error-type u32vector)
(define-error-type s64vector)
(define-error-type u64vector)
(define-error-type f32vector)
(define-error-type f64vector)
