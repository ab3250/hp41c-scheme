;;;; srfi-4-checks.impl.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(import scheme
  (srfi 4)
  (only type-checks-basic define-check-type)
  srfi-4-errors)

(define-check-type s8vector)
(define-check-type u8vector)
(define-check-type s16vector)
(define-check-type u16vector)
(define-check-type s32vector)
(define-check-type u32vector)
(define-check-type s64vector)
(define-check-type u64vector)
(define-check-type f32vector)
(define-check-type f64vector)
