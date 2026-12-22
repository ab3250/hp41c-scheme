;;;; srfi.27.cauchys.scm
;;;; Kon Lovett, Dec '17
;;;; Kon Lovett, Jun '17
;;;; Kon Lovett, May '06

; Chicken Generic Arithmetic! (would use fp routines, except for the "real" constraint)

(module srfi.27.cauchys

(;export
  *make-random-cauchys
  make-random-cauchys)

(import scheme
  (chicken base)
  (chicken type)
  (only (type-checks-numbers scheme) check-real)
  (only type-checks-structured check-procedure)
  (srfi 27)
  srfi-27-distributions-support)

;;;

(include-relative "srfi-27-common-types")

(: *make-random-cauchys (number number random-real-function -> number-function))
(: make-random-cauchys (#!rest -> number-function procedure))

;;; Cauchy distribution

(define (*make-random-cauchys median sigma randoms)
  (lambda ()
    (+ median (* sigma (tan (* *pi* (- (randoms) 0.5)))))) )

(define (make-random-cauchys #!key (median 0) (sigma 1) (randoms (current-random-real)))
  (check-real 'make-random-cauchys median 'median)
  (check-positive-real 'make-random-cauchys sigma 'sigma)
  (check-procedure 'make-random-cauchys randoms 'randoms)
  (values (*make-random-cauchys median sigma randoms)
          (lambda () (values median sigma randoms))) )

) ;module srfi.27.cauchys
