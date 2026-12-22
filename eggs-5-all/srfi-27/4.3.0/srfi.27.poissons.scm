;;;; srfi.27.poissons.scm
;;;; Kon Lovett, Dec '17
;;;; Kon Lovett, Jun '17
;;;; Kon Lovett, May '06

; Chicken Generic Arithmetic! (would use fp routines, except for the "real" constraint)

(module srfi.27.poissons

(;export
  *make-random-poissons
  make-random-poissons)

(import scheme
  (chicken base)
  (chicken type)
  (chicken fixnum)
  (only (type-checks-numbers scheme) check-real)
  (only type-checks-structured check-procedure)
  (srfi 27)
  srfi-27-distributions-support)

;;;

(include-relative "srfi-27-common-types")

(: *make-random-poissons (number random-real-function -> number-function))
(: make-random-poissons (#!rest -> number-function procedure))

;;; Poisson distribution

(define (*make-random-poissons mu randoms)
  (let ((emu (exp (- mu))))
    (lambda ()
      ;FIXME O(mu) but O(log(mu)) desired for >> mu
      (do ((m 0 (fx+ 1 m))
           (prod (randoms) (* prod (randoms))))
          ((<= prod emu) m)))) )

(define (make-random-poissons #!key mu randoms)
  ;delay the argument check until known if supplied or default
  (let ((mu (if (not mu) 1
                (check-nonnegative-real 'make-random-poissons mu 'mu)))
        (randoms (if (not randoms) (current-random-real)
                     (check-procedure 'make-random-poissons randoms 'randoms))) )
    (values (*make-random-poissons mu randoms)
            (lambda () (values mu randoms))) ) )

) ;module srfi.27.poissons
