;;;; fp-utils.scm  -*- Scheme -*-
;;;; Kon Lovett, Sep '18
;;;; Kon Lovett, May '17

;;;; Issues
;;
;; - all instances of (fl< -0.0 0.0) found ?

(module fp-utils

(;export
  ;
  fpsummation
  ;
  fprandom
  ;
  fpmodulo fpquotient fpremainder
  ;
  fptruncate-with-precision fpround-with-precision
  fpceiling-with-precision fpfloor-with-precision
  fptruncate/to fpround/to fpceiling/to fpfloor/to
  ;
  fpdistance fpdistance*
  ;
  fpmax-and-min
  ;
  fp~= fp~<= fp~>=)

(import scheme
  (chicken base)
  (chicken foreign)
  (chicken type)
  (chicken flonum)
  (chicken fixnum)
  fx-utils
  fp-inlines)

;;;

(: fpsum ((list-of float) --> float))
(: C_fmod (float float --> float))
(: C_remainder (float float --> float))
(: fpmodulo (float float --> float))
(: fpquotient (float float --> float))
(: fpremainder (float float --> float))
(: fptruncate-with-precision (float #!optional (or float fixnum) --> float))
(: fpround-with-precision (float #!optional (or float fixnum) --> float))
(: fpceiling-with-precision (float #!optional (or float fixnum) --> float))
(: fpfloor-with-precision (float #!optional (or float fixnum) --> float))
(: fpdistance (float float float float --> float))
(: fpdistance* (float float float float --> float))
(: fpquo-and-rem (float float --> float float))
(: fpmax-and-min (float #!rest float --> float float))
(: fprandom (#!optional (or float fixnum) (or float fixnum) -> float))
(: fp~= (float float #!optional float --> boolean))
(: fp~<= (float float #!optional float --> boolean))
(: fp~>= (float float #!optional float --> boolean))

;;

(define (fpsummation ls)
  (if (null? ls)
    0.0
    ;Kahan Summation Formula
    (let sum ((s (car ls)) (c 0.0) (ls (cdr ls)))
      (if (null? ls)
        s
        (let* (
          (y (fp- (car ls) c))
          (t (fp+ s y)) )
          (sum t (fp- (fp- t s) y) (cdr ls)) ) ) ) ) )

;;;

(define C_fmod (foreign-lambda double "fmod" double double))

(define C_remainder (foreign-lambda double "remainder" double double))

;;

(define (fpmodulo x y) (fptruncate (C_fmod x y)))

(define (fpquotient x y) (fptruncate (fp/ x y)))

(define (fpremainder x y) (fptruncate (C_remainder x y)))

;;;

;(so no conversion)
(define-constant PRECISION-DEFAULT 4.0)

(define-syntax make-unary-with-precision
  (syntax-rules ()
    ((make-unary-with-precision ?op)
      (lambda (n #!optional (p PRECISION-DEFAULT))
        (if (fpzero? (exact->inexact p))
          (?op n)
          (let ((pf (fpprecision-factor p)))
            (fp/ (?op (fp* n pf)) pf) ) ) ) ) ) )

;;

(define fptruncate-with-precision (make-unary-with-precision fptruncate))
(define fpround-with-precision (make-unary-with-precision fpround))
(define fpceiling-with-precision (make-unary-with-precision fpceiling))
(define fpfloor-with-precision (make-unary-with-precision fpfloor))

(define fptruncate/to fptruncate-with-precision)
(define fpround/to fpround-with-precision)
(define fpceiling/to fpceiling-with-precision)
(define fpfloor/to fpfloor-with-precision)

;;

(define (fpdistance x1 y1 x2 y2) (fpsqrt (fpdistance* x1 y1 x2 y2)))

(define (fpdistance* x1 y1 x2 y2) (fp+ (fpsqr (fp- x1 x2)) (fpsqr (fp- y1 y2))))

;;

(define (fpquo-and-rem fpn fpd) (values (fpquotient fpn fpd) (fpremainder fpn fpd)))

;;

(define (fpmax-and-min fp . fps)
  (let loop ((fps fps) (mx fp) (mn fp))
    (if (null? fps)
      (values mx mn)
      (let ((cur (car fps)))
        (loop (cdr fps) (fpmax mx cur) (fpmin mn cur)) ) ) ) )

;;

(define-inline (*fpinv x) (if (fpzero? x) 0.0 (fp/ 1.0 x)))
(define-inline (*fpinvfx x) (inexact->exact (*fpinv x)))
(define-inline (*fxinvfp x) (*fpinv (exact->inexact x)))
(define (fprandom #!optional (lim most-positive-fixnum) (low 0))
  (cond
    ((and (fixnum? lim) (fixnum? low))
      (if (fx>= low lim)
        (error 'fprandom "range swapped" lim low)
        ;invert maps fx to fp result
        (*fxinvfp (fxrandom lim low)) ) )
    ((and (flonum? lim) (flonum? low))
      (if (fp>= low lim)
        (error 'fprandom "range swapped" lim low)
        ;invert & swap maps fp to fx parameters
        ;result will be in [low .. lim]
        (fprandom (*fpinvfx low) (*fpinvfx lim)) ) )
    (else
      (error 'fprandom "no mixed-mode" lim low) ) ) )

;;

(define (fp~= x y #!optional (eps flonum-epsilon))
  ;NOTE minimum/maximum-flonum is smallest/largest positive normal flonum
  (or
    (fp= x y)
    (let* (
      (d (fp- x y))
      (abs-d (fpabs d)) )
      (cond
        ;either 0 argument or << relative error?
        ((or (fpzero? x) (fpzero? y) (fp< abs-d minimum-flonum))
          (fp< abs-d (fp* eps minimum-flonum)) )
        ;ensure |x| <= |y| so no /0
        ((fp> (fpabs x) (fpabs y))
          (fp~= y x eps) )
        (else
          (fp< (fpabs (fp/ d y)) eps) ) ) ) ) )

(define (fp~<= x y #!optional (eps flonum-epsilon)) (or (fp< x y) (fp~= x y eps)))

(define (fp~>= x y #!optional (eps flonum-epsilon)) (or (fp> x y) (fp~= x y eps)))

#|
;;

(define-constant SQRT5 161/72)

(: fibonacci (number --> number))
;
(define (fibonacci n)
  (if (not (positive? n))
    0
    (floor
      (- (* (/ 1 SQRT5) (expt (/ (+ 1 SQRT5) 2) n))
         (* (/ 1 SQRT5) (expt (/ (- 1 SQRT5) 2) n)))) ) )

;https://oeis.org/A002163
(define-constant FPSQRT5 2.23606797749978969640917366873127623544061835961152572427089724541052092563780489941441440837878227)

(: fp! (float --> float))
;
(define (fp! n)
  (if (not (fppositive? n))
    0.0
    (fpfloor
      (fp- (fp* (/ 1 FPSQRT5) (expt (fp/ (+ 1 FPSQRT5) 2.0) n))
           (fp* (/ 1 FPSQRT5) (expt (fp/ (- 1 FPSQRT5) 2.0) n)))) ) )
|#

) ;fp-utils
