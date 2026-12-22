;;;; srfi.27.triangles.scm
;;;; Kon Lovett, Dec '17
;;;; Kon Lovett, Jun '17
;;;; Kon Lovett, May '06

; Chicken Generic Arithmetic! (would use fp routines, except for the "real" constraint)

(module srfi.27.triangles

(;export
  *make-random-triangles
  make-random-triangles)

(import scheme
  (chicken base)
  (chicken type)
  (only (type-checks-numbers scheme) check-real)
  (only (type-checks-numbers interval) check-open-interval check-closed-interval)
  (only type-checks-structured check-procedure)
  (srfi 27)
  srfi-27-distributions-support)

;;;

(include-relative "srfi-27-common-types")

(: *make-random-triangles (number number number random-real-function -> number-function))
(: make-random-triangles (#!rest -> number-function procedure))

;;; Triangle distribution

;; s - smallest, m - most probable, l - largest

(define (*make-random-triangles s m l randoms)
  (let ((d1 (- m s))
        (d2 (- l s))
        (d3 (sqrt (- l m))) )
    (let ((q1 (/ d1 d2) )
          (p1 (sqrt (* d1 d2)) ) )
      ;
      (lambda ()
        (let ((u (randoms)))
          (if (<= u q1)
              (+ s (* p1 (sqrt u)))
              (- l (* d3 (sqrt (- (* d2 u) d1))))))))) )

(define (make-random-triangles #!key s m l randoms)
  ;delay the argument check until known if supplied or default
  (let ((s (if (not s) 0
               (check-real 'make-random-triangles s 's)))
        (l (if (not l) 1
               (check-real 'make-random-triangles l 'l)))
        (m (if (not m) 1/2
               (check-real 'make-random-triangles m 'm)))
        (randoms (if (not randoms) (current-random-real)
                     (check-procedure 'make-random-triangles randoms 'randoms))) )
    (check-real-open-interval 'make-random-triangles l s +inf.0 'l)
    (check-real-closed-interval 'make-random-triangles m s l 'm)
    (values (*make-random-triangles s m l randoms)
            (lambda () (values s m l randoms))) ) )

) ;module srfi.27.triangles
