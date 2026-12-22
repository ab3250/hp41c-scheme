;;;; srfi.27.binomials.scm
;;;; Kon Lovett, Dec '17
;;;; Kon Lovett, Jun '17
;;;; Kon Lovett, May '06

; Chicken Generic Arithmetic! (would use fp routines, except for the "real" constraint)

(module srfi.27.binomials

(;export
  *make-random-binomials
  make-random-binomials)

(import scheme
  (chicken base)
  (chicken type)
  (chicken fixnum)
  (only (type-checks-numbers scheme) check-real)
  (only (type-checks-numbers integer) check-natural-integer)
  (only type-checks-structured check-procedure)
  (srfi 27)
  srfi-27-distributions-support
  (srfi 27 bernoullis))

;;;

(include-relative "srfi-27-common-types")

(: *make-random-binomials (number number random-real-function -> number-function))
(: make-random-binomials (#!rest -> number-function procedure))

;;; Binomial distribution

(define (*make-random-binomials t p randoms)
  (let ((bernoullis (*make-random-bernoullis p randoms)))
    ;FIXME O(t) but O(log(t)) desired for >> t
    (if (fixnum? t)
        (lambda ()
          (do ((i 0 (fx+ 1 i))
               (n 0 (if (bernoullis) (fx+ 1 n) n)))
              ((fx<= t i) n)))
        (lambda ()
          (do ((i 0 (add1 i))
               (n 0 (if (bernoullis) (add1 n) n)))
              ((<= t i) n))))) )

(define (make-random-binomials #!key t p randoms)
  ;delay the argument check until known if supplied or default
  (let ((t (if (not t) 1
               (check-natural-integer 'make-random-binomials t 't)))
        (p (if (not p) 1/2
               (check-real-unit 'make-random-binomials p 'p)))
        (randoms (if (not randoms) (current-random-real)
                     (check-procedure 'make-random-binomials randoms 'randoms))) )
    (values (*make-random-binomials t p randoms)
            (lambda () (values t p randoms))) ) )

) ;module srfi.27.binomials
