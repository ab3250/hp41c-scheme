;;;; srfi-4-checks.impl.scm

(import scheme
  (srfi 4)
  (only type-checks define-check-type)
  srfi-4-errors)

(define (any? x) #t)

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
