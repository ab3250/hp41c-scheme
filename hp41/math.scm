;;;; hp41/math.scm -- SIN, LOG, Y^X and friends
;;;; hp41c-scheme v1.1.0 -- made by Claude AI
;;;
;;; Scheme's own sin, log and so on work in floating point, which is
;;; good for about 16 digits.  We need 10, so there is room to spare,
;;; as long as we never subtract two nearly equal floats.  Where that
;;; could happen, we do the subtraction with exact numbers first.
;;;
;;; Angles are in degrees.  RAD and GRAD modes come later.

(define-library (hp41 math)

  (export real->hp
          hp-sqrt hp-square hp-inverse
          hp-int hp-frc hp-abs hp-mod
          hp-ln hp-log hp-exp hp-exp10 hp-power
          hp-sin hp-cos hp-tan hp-asin hp-acos hp-atan
          pi hp-pi
          polar->x polar->y xy->radius xy->angle)

  (import (scheme base)
          (scheme inexact)
          (hp41 number))

  (begin

    ;;; --- Results -----------------------------------------------------

    ;; Scheme may hand back a float, a complex number, infinity or "not
    ;; a number".  Turn any of them into an hp or a calculator error.
    (define (real->hp value)
      (cond ((or (not (number? value)) (not (real? value)) (nan? value))
             (fail "DATA ERROR"))
            ((infinite? value) (fail "OUT OF RANGE"))
            (else (exact->hp (exact value)))))

    ;; Make an hp function from one on ordinary exact numbers.
    (define (on-number function)
      (lambda (x) (real->hp (function (hp->exact x)))))

    (define (data-error) (fail "DATA ERROR"))

    ;;; --- Simple ones -------------------------------------------------

    (define one (exact->hp 1))

    (define (hp-square x) (hp* x x))
    (define (hp-inverse x) (hp/ one x))
    (define hp-sqrt (on-number sqrt))         ; complex -> DATA ERROR

    (define pi (* 4 (atan 1)))
    (define hp-pi (real->hp pi))

    ;; -3.7 is -3 and -0.7.
    (define hp-int (on-number truncate))
    (define hp-frc (on-number (lambda (x) (- x (truncate x)))))
    (define hp-abs (on-number abs))

    ;; What is left of y after taking away whole x's.
    (define (hp-mod y x)
      (let ((y (hp->exact y)) (x (hp->exact x)))
        (real->hp (if (zero? x) y (- y (* x (floor (/ y x))))))))

    ;;; --- Logarithms --------------------------------------------------

    ;; Near 1, (log x) loses digits: 1.000000001 as a float is already
    ;; slightly wrong, and only the tiny part after the 1 matters.  So
    ;; use ln x = 2 (z + z^3/3 + z^5/5 + ...) with z = (x-1)/(x+1),
    ;; which starts with an exact subtraction.
    (define (ln x)
      (cond ((<= x 0) (data-error))
            ((< 9/10 x 11/10)
             (let* ((z  (inexact (/ (- x 1) (+ x 1))))
                    (z2 (* z z)))
               (let loop ((power z) (k 1) (sum 0.0))
                 (if (> k 25)
                     (* 2 sum)
                     (loop (* power z2) (+ k 2) (+ sum (/ power k)))))))
            (else (log (inexact x)))))

    (define hp-ln  (on-number ln))
    (define hp-log (on-number (lambda (x) (/ (ln x) (log 10.0)))))

    ;;; --- Powers ------------------------------------------------------

    ;; y^x for y > 0.  A big x would magnify the tiny error in turning y
    ;; into a float, so the whole part of x is done with exact numbers.
    (define (power y x)
      (let ((size (* (inexact x) (/ (ln y) (log 10.0)))))  ; log10 of answer
        (cond ((> size 101) (fail "OUT OF RANGE"))
              ((< size -101) 0)
              (else
               (let* ((whole    (floor x))
                      (fraction (- x whole)))
                 (* (whole-power y whole)
                    (if (zero? fraction)
                        1
                        (exact (expt (inexact y) (inexact fraction))))))))))

    ;; Multiply y by itself n times, by repeated squaring.  Rounding to
    ;; 40 digits on the way keeps the numbers small.
    (define (whole-power y n)
      (cond ((negative? n) (/ 1 (whole-power y (- n))))
            ((zero? n) 1)
            ((even? n) (round-40 (square (whole-power y (quotient n 2)))))
            (else (round-40 (* y (whole-power y (- n 1)))))))

    (define (round-40 q)
      (let* ((digits (- (string-length (number->string (numerator q)))
                        (string-length (number->string (denominator q)))))
             (scale  (expt 10 (- 40 digits))))
        (/ (round (* q scale)) scale)))

    (define hp-exp   (on-number (lambda (x)
                                  (if (< x -300) 0 (exp (inexact x))))))
    (define hp-exp10 (on-number (lambda (x) (power 10 x))))

    ;; Y^X.  A negative y needs a whole x.
    (define (hp-power y x)
      (let ((y (hp->exact y)) (x (hp->exact x)))
        (real->hp
         (cond ((positive? y) (power y x))
               ((zero? y) (if (positive? x) 0 (data-error)))
               ((not (integer? x)) (data-error))
               ((even? x) (power (- y) x))
               (else (- (power (- y) x)))))))

    ;;; --- Angles ------------------------------------------------------

    (define (degrees->radians d) (* (inexact d) (/ pi 180)))
    (define (radians->degrees r) (* r (/ 180 pi)))

    ;; Split an angle into a number of quarter turns (0 to 3) and what
    ;; is left, from -45 to 45.  This is exact, so sin 180 is really 0.
    (define (call-with-quarters d receive)
      (let* ((quarters (floor (+ (/ d 90) 1/2)))
             (left     (- d (* 90 quarters))))
        (receive (modulo quarters 4) left)))

    (define (sin-degrees d)
      (call-with-quarters d
        (lambda (quarter left)
          (let ((s (lambda ()
                     (if (zero? left) 0 (sin (degrees->radians left)))))
                (c (lambda ()
                     (if (zero? left) 1 (cos (degrees->radians left))))))
            (case quarter
              ((0) (s))
              ((1) (c))
              ((2) (- (s)))
              (else (- (c))))))))

    (define (cos-degrees d) (sin-degrees (+ d 90)))

    (define hp-sin (on-number sin-degrees))
    (define hp-cos (on-number cos-degrees))
    (define hp-tan
      (on-number
       (lambda (d)
         (let ((c (cos-degrees d)))
           (if (zero? c) (data-error) (/ (sin-degrees d) c))))))

    ;; sqrt(1 - x^2), with the subtraction done exactly.
    (define (other-side x)
      (if (> (abs x) 1)
          (data-error)
          (sqrt (inexact (- 1 (* x x))))))

    ;; The angle of the point (x, y), in degrees.
    (define (angle y x)
      (if (and (zero? y) (zero? x))
          0
          (radians->degrees (atan (inexact y) (inexact x)))))

    (define hp-asin (on-number (lambda (x) (angle x (other-side x)))))
    (define hp-acos (on-number (lambda (x) (angle (other-side x) x))))
    (define hp-atan (on-number (lambda (x) (angle x 1))))

    ;;; --- Polar and rectangular ---------------------------------------

    (define (polar->x radius degrees)
      (hp* radius (hp-cos degrees)))
    (define (polar->y radius degrees)
      (hp* radius (hp-sin degrees)))
    (define (xy->radius x y)
      (let ((x (hp->exact x)) (y (hp->exact y)))
        (real->hp (sqrt (+ (* x x) (* y y))))))
    (define (xy->angle x y)
      (real->hp (angle (hp->exact y) (hp->exact x))))))
