;;;; srfi.27.paretos.scm
;;;; Kon Lovett, Dec '17
;;;; Kon Lovett, Jun '17
;;;; Kon Lovett, May '06

; Chicken Generic Arithmetic! (would use fp routines, except for the "real" constraint)

(module srfi.27.paretos

(;export
  *make-random-paretos
  make-random-paretos)

(import scheme
  (chicken base)
  (chicken type)
  (only (type-checks-numbers scheme) check-real)
  (only type-checks-structured check-procedure)
  (srfi 27)
  srfi-27-distributions-support
  (srfi 27 gammas)
  (srfi 27 exponentials))

;;;

(include-relative "srfi-27-common-types")

(: *make-random-paretos (number number random-real-function -> number-function))
(: make-random-paretos (#!rest -> number-function procedure))

;;; Pareto distribution

(define (*make-random-paretos alpha xmin randoms)
  (let ((gammas (*make-random-gammas alpha (*reciprocal xmin) randoms)))
    (*make-random-exponentials 1 (lambda () (*reciprocal (+ xmin (gammas)))))) )

(define (make-random-paretos #!key alpha xmin randoms)
  ;delay the argument check until known if supplied or default
  (let ((alpha (if (not alpha) 1
                   (check-positive-real 'make-random-paretos alpha 'alpha)))
        (xmin (if (not xmin) 1
                  (check-positive-real 'make-random-paretos xmin 'xmin)))
        (randoms (if (not randoms) (current-random-real)
                     (check-procedure 'make-random-paretos randoms 'randoms))) )
    (values (*make-random-paretos alpha xmin randoms)
            (lambda () (values alpha xmin randoms))) ) )

) ;module srfi.27.paretos
