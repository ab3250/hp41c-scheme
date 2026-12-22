;;;; srfi-27-distributions-support.scm
;;;; Kon Lovett, Dec '17

; Chicken Generic Arithmetic!
; (could use fp/fl routines since only floating-point arithmetic)

(module srfi-27-distributions-support

(;export
  nonzero-real? check-nonzero-real error-nonzero-real
  nonnegative-real? check-nonnegative-real error-nonnegative-real
  positive-real? check-positive-real error-positive-real
  check-real-open-interval
  check-real-closed-interval
  check-real-unit
  ;
  *reciprocal *-reciprocal)

(import scheme
  (chicken base)
  (chicken fixnum)
  (chicken flonum)
  (only type-checks-basic define-check+error-type)
  (only type-errors-basic error-argument-type)
  (only (type-checks-numbers scheme) check-real)
  (only (type-checks-numbers interval) check-open-interval check-closed-interval)
  (only type-checks-structured check-procedure)
  ;could be finer-grain but emphisizes not a requirement
  (srfi 27))

;;; Chicken Generic Arithmetic Argument Checks

(define (nonzero-real? obj)
  (and (real? obj) (not (zero? obj))) )

(define (nonnegative-real? obj)
  (and (real? obj) (not (negative? obj))) )

(define (positive-real? obj)
  (and (real? obj) (positive? obj)) )

(define-check+error-type nonzero-real)
(define-check+error-type nonnegative-real)
(define-check+error-type positive-real)

(define (check-real-open-interval loc obj mn mx #!optional argnam)
  (check-real loc obj argnam)
  (check-real loc mn argnam)
  (check-real loc mx argnam)
  (check-open-interval loc obj mn mx argnam)
  obj )

(define (check-real-closed-interval loc obj mn mx #!optional argnam)
  (check-real loc obj argnam)
  (check-real loc mn argnam)
  (check-real loc mx argnam)
  (check-closed-interval loc obj mn mx argnam)
  obj )

(define (check-real-unit loc obj #!optional argnam)
  (check-real-closed-interval loc obj 0 1 argnam) )

;;; Mathh

;TODO in case special processing needed near limits

(define-syntax *reciprocal
  (syntax-rules ()
    ((*reciprocal ?n)
      (let ((n ?n)) (/ 1 n)) ) ) )

(define-syntax *-reciprocal
  (syntax-rules ()
    ((*-reciprocal ?n)
      (let ((n ?n)) (/ -1 n)) ) ) )

) ;module srfi-27-distributions-support
