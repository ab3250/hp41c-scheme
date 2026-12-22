;;;; math-utils-test.scm  -*- Scheme -*-
;;;; Kon Lovett, Oct '22

(import (test-utils gloss) (only (chicken format) format))

(import test (test-utils test))

(test-begin "Math Utils")

;;;

(import math-utils)
(import (chicken fixnum) (chicken random) (only (chicken string) conc))
(import (only (srfi 1) for-each))

(cond-expand
  (compiling
    (glossln)
    (gloss "*****")
    (gloss "* Compiler warnings are expected")
    (gloss "*****") )
  (else) )

;;

(define-syntax test-vnam
  (syntax-rules ()
    ((test-vnam ?nm ?e0 ...)
      (conc #\( '?nm (apply conc (flatten `(#\space ,?e0) ...)) #\)) ) ) )

;;

(define ((least-squares-error m e) pt)
  (- (cdr pt) (+ (* m (car pt)) e)) )

(define (average-least-squares-error m e pts)
  (apply average (map (least-squares-error m e) pts)) )

(define (fibonacci/baseline n)
  (case n
    ((0) 0)
    ((1) 1)
    (else (+ (fibonacci/baseline (- n 1)) (fibonacci/baseline (- n 2)))) ) )

;lush
(define (harmonic/baseline n)
  (let loop ((i 1) (z 0))
    (if (< n i) z
        (loop (+ i 1) (+ z (/ i)))) ) )


#; ;UNUSED
(define (approx-points b e pts)
  (map (lambda (c)
         (cons (exact->inexact (car c))
               (exact->inexact (round (+ (* b (car c)) e)))))
       pts))

;;

(define PI (acos -1))

(define some-pts '((0 . 0) (1 . 2) (2 . 4) (3 . 8) (4 . 16)))
(define data-pts '((1.47 . 52.21) (1.50 . 53.12) (1.52 . 54.48)
                   (1.55 . 55.84) (1.57 . 57.20) (1.60 . 58.57)
                   (1.63 . 59.93) (1.65 . 61.29) (1.68 . 63.11)
                   (1.70 . 64.47) (1.73 . 66.28) (1.75 . 68.10)
                   (1.78 . 69.92) (1.80 . 72.19) (1.83 . 74.46)))

;;

(test-group "Sqr/cub/..."
  (test 100 (sqr 10))
  (test 1000 (cub 10))
  (test 50 (pct 25 200))
  (test 25 (pctg 50 200))
)

(test-group "Fp +/-"
  (test (fpsucc PI 1) (fpsucc PI))
  (test (fpsucc PI 3) (fpsucc (fpsucc (fpsucc PI))))

  (test (fppred PI 1) (fppred PI))
  (test (fppred PI 3) (fppred (fppred (fppred PI))))
)

(test-group "Distance"
  (test 3 (manhattan-distance (caar some-pts) (cdar some-pts) (caadr some-pts) (cdadr some-pts)))
  (test 3 (manhattan-distance (car some-pts) (cadr some-pts)))
  (test '(3 3 5 9) (manhattan-distances some-pts))

  (parameterize ((current-test-epsilon 0.001))
    (test 2.236 (euclidian-distance (caar some-pts) (cdar some-pts) (caadr some-pts) (cdadr some-pts)))
    (test 2.236 (euclidian-distance (car some-pts) (cadr some-pts)))
    (for-each (lambda (td ad) (test "euclidian-distances elm" td ad))
              '(2.236 2.236 4.123 8.062) (euclidian-distances some-pts))
  )
)

(test-group "Integer-log"
  (test '(6 123/64) (receive (integer-log 123 2)))
  (test '(2 123/64) (receive (integer-log 123 8)))
  (test '(2 123/100) (receive (integer-log 123 10)))
  (test '(1 123/16) (receive (integer-log 123 16)))
)

(test-group "Trapezoid"
   (define area-3ln (trapezoid (lambda (x) (* 3 (log x))) 3 4))
   (define data-pts/exact
           (map (lambda (x) (cons (inexact->exact (car x)) (inexact->exact (cdr x))))
                data-pts))

   (test-assert (procedure? area-3ln))
   (test 3.7478 (area-3ln 10))
   (test 3.7480 (area-3ln 10000))
)

(define TST-LS-1 '(4 5 4 5))

(test-group "List Opers"
  (test 4 (minimum TST-LS-1))
  (test 5 (maximum TST-LS-1))
  (test 1 (range-value TST-LS-1))
)

(test-group "Average"
  (test-error (*average 23 TST-LS-1))
  (test 9/2 (*average TST-LS-1))

  (test-error (average TST-LS-1))
  (test 1 (average 1))
  (test 2 (average 1 3))
  (test 3 (average 1 3 5))
  (test 9/2 (average 4 5))
  (test 9/2 (average 4 5 4 5))

  (test 183/7 (average* 69 '((1 3 5) (4 5)) 96))
)

(define (binomial-naive n k)
  (/ (*factorial/memo n)
     (* (*factorial/memo k) (*factorial/memo (- n k)))) )

(test-group "Binomial"
  (test 70 (binomial 8 4))

  (test-error (binomial 4 8))
  (test-error (binomial 4 -2))
  (test-error (binomial 0 2))

  (do ((n 1 (+ n 1))) ((= n 4))
    (do ((k 1 (+ k 1))) ((= k 4))
      (if (<= k n)
          (test (binomial-naive n k) (binomial n k))
          (test-error (binomial n k)) ) ) )

  (test 70 (binomial/memo 8 4))

  (test-error (binomial/memo 4 8))
  (test-error (binomial/memo 4 -2))
  (test-error (binomial/memo 0 2))

  (do ((n 1 (+ n 1))) ((= n 4))
    (do ((k 1 (+ k 1))) ((= k 4))
      (if (<= k n)
          (test (binomial-naive n k) (binomial/memo n k))
          (test-error (binomial/memo n k)) ) ) )
)

(test-group "Prime"
  ;1st N primes
  (define (generate-primes n)
    (assert (integer? n)
            'generate-primes "bad argument type - not integer" n)
    (assert (not (negative? n))
            'generate-primes "bad argument type - not positive" n)
    (let ((+n+ n)
          (ps (primes)) )
      (lambda ()
        (if (zero? +n+) #!eof
            (let ((p (ps)))
              (set! +n+ (- +n+ 1))
              p ) ) ) ) )

  (define (gen->lst gen)
    (let loop ((ls '()))
      (let ((r (gen)))
        (if (eof-object? r) (reverse ls)
            (loop (cons r ls))) ) ) )

  (test-assert-each "not" (n) (not (prime? n)) '(-1 0 1 4 99 1024))
  (test-assert-each "is" (n) (prime? n) '(2 3 5 127 1237))
  (test-assert (prime? 127))

  (test-error (gen->lst (generate-primes -1)))
  (test '() (gen->lst (generate-primes 0)))
  (test '(2) (gen->lst (generate-primes 1)))
  (test '(2 3) (gen->lst (generate-primes 2)))
  (test '(2 3 5 7) (gen->lst (generate-primes 4)))
)

(test-group "Least Squares (error 0)"
  (receive (m e) (least-squares some-pts)
    (test 0 (average-least-squares-error m e some-pts)) )
  (receive (m e) (least-squares data-pts)
    (test 0.0 (average-least-squares-error m e data-pts)) )
)

;https://en.wikipedia.org/wiki/Cross-ratio
(test-group "Cross Ratio (identity)"
  (let* ((a 1) (b 2) (c 3) (d 4)
         (l (cross-ratio a b c d)))
    (test 4/3 l)
    (test (/ 1 l)       (cross-ratio a b d c))
    (test (/ 1 (- 1 l)) (cross-ratio a c d b))
    (test (- 1 l)       (cross-ratio a c b d))
    (test (/ l (- l 1)) (cross-ratio a d c b))
    (test (/ (- l 1) l) (cross-ratio a d b c)) )
)

(test-group "Interest"
  (test 1758.0 (simple-interest 0.043 4 1500))
  (test 1887.0 (simple-interest 0.043 6 1500))

  (test 1780.42 (compound-interest 0.043 6 4 1500))
  (test 1938.84 (compound-interest 0.043 4 6 1500))
)

(test-group "Log-with-base"
  (define log256 (log-with-base 256))
  (test-assert (procedure? log256))
  (test "log/base 256" 9 (inexact->exact (round (log256 995972255318008407568))))
)

(test-group "Coprime"
  (test-assert (coprime? 2 1))
  (test-assert (coprime? 3 1))
  (test-assert (coprime? 81 19))
  (test-assert (coprime? 1 1))
  (test-assert (not (coprime? 9 3)))
  (test-assert (coprime? (* 3 7) (* 5 19)))
  (test-assert (not (coprime? (* 3 7 5) (* 5 19 2))))
  (test-assert (coprime? 6 10 15))
)

(test-group "Pairwise coprime"
  (test-assert (pairwise-coprime? 10 7 33 13))
  (test-assert (not (pairwise-coprime? 10 7 33 14)))
  (test-assert (not (pairwise-coprime? 6 10 15)))
)

(test-group "*coprime"
  (test-assert (fxcoprime? 2 1))
  (test-assert (fxcoprime? 3 1))
  (test-assert (fxcoprime? 81 19))
  (test-assert (fxcoprime? 1 1))
  (test-assert (not (fxcoprime? 9 3)))
  (test-assert (fxcoprime? (* 3 7) (* 5 19)))
  (test-assert (not (fxcoprime? (* 3 7 5) (* 5 19 2))))
)

(test-group "@prec"
  (test 3.141 (@prec 3 PI))
  (test 3.0 (@prec 0 PI))
  (test 3.14159 (@prec 5 PI))
)

(test-group "To-places"
  (test 3.141 (to-places 3 (truncate PI)))
  (test 3.0 (to-places 0 (truncate PI)))
  (test 3.14159 (to-places 5 (truncate PI)))
)

(test-group "Slope"
  (test -6 (slope (cons 4 15) (cons 3 21)))
  (test 1/2 (slope 1 2 13 8))
  (test +inf.0 (slope 1 2 1 8))
  (test 0 (slope 1 2 13 2))
  (test -inf.0 (slope (cons 3 21) (cons 3 15)))
)

;; Series

(test-group "Fibonacci"
  (test 55 (fibonacci/baseline 10))

  (test-group "Approx fib"
    (test-error (fibonacci/approximate 'a))
    (test (fibonacci/baseline 10) (inexact->exact (floor (fibonacci/approximate 10))))
  )

  (test-group "True fib"
    (test-error (*fibonacci 'a))
    (test-error (fibonacci 'a))
    (test (fibonacci/baseline 10) (*fibonacci 10))
    (test (fibonacci/baseline 10) (fibonacci 10))
    (test-error (*fibonacci/memo 'a))
    (test-error (fibonacci/memo 'a))
    (test (fibonacci/baseline 10) (*fibonacci/memo 10))
    (test (fibonacci/baseline 10) (fibonacci/memo 10))
  )
)

(test-group "Factorial"
  (test-group "Errors"
    (test-error (factorial 'a))
  )

  (test-group "Expects"
    (test 1 (factorial 0))
    (test 1 (factorial 1))
    (test 2 (factorial 2))
    (test 6 (factorial 3))
    (test 720 (factorial 6))
  )

  (test-group "Approximate"
    (define DIVERGE-I 18)
    (do ((i 0 (add1 i)))
        ((< (sub1 DIVERGE-I) i))
      (test (test-vnam factorial/approximate i)
            (factorial i) (factorial/approximate i)) )
    (test-assert (format "factorial/approximate diverges @ ~A" DIVERGE-I)
                 (not (= (factorial DIVERGE-I) (factorial/approximate DIVERGE-I))))
  )
)

(test-group "Factorial/memo"
  (test-group "Errors"
    (test-error (*factorial/memo 'a))
    (test-error (factorial/memo 'a))
  )

  (test-group "Factorial/memo"
    (do ((i 0 (add1 i)))
        ((< 6 i))
      (test (test-vnam *factorial/memo i)
            (factorial i) (*factorial/memo i))
      (test (test-vnam factorial/memo i)
            (factorial i) (factorial/memo i)) )
  )
)

(define *ftr* 5)
;(define *ftr* (fxrand))

(test-group "Factorial+-" ;"factorial±"
  (define (fxrand #!optional (rng most-positive-fixnum)) (pseudo-random-integer rng))

  (test-group "Errors"
    (test-error (*factorial- 'a 4))
    (test-error (*factorial+ 'a 4))
    (test-error (factorial- 'a 4))
    (test-error (factorial+ 'a 4))
  )

  (test-group "Expects" ;"factorial±"
    ;https://en.wikipedia.org/wiki/Falling_and_rising_factorials
    (test (test-vnam *factorial- *ftr* 0)
          1 (*factorial- *ftr* 0))
    (test (test-vnam *factorial- *ftr* 0)
          1 (*factorial+ *ftr* 0))
    (test (test-vnam *factorial- *ftr* 1)
          *ftr* (*factorial- *ftr* 1))
    (test (test-vnam *factorial- *ftr* 1)
          *ftr* (*factorial+ *ftr* 1))
    (test (test-vnam *factorial- *ftr* 2)
          (- (square *ftr*) *ftr*) (factorial- *ftr* 2))
    (test (test-vnam *factorial- *ftr* 2)
          (+ (square *ftr*) *ftr*) (factorial+ *ftr* 2))
    ;quit while ahead
    (test (test-vnam *factorial- *ftr* 4)
          (+ (- (expt *ftr* 4) (* 6 (cube *ftr*)))
             (- (* 11 (square *ftr*)) (* 6 *ftr*)))
          (*factorial- *ftr* 4))
    (test (test-vnam *factorial- *ftr* 4)
          (+ (expt *ftr* 4) (* 6 (cube *ftr*))
             (* 11 (square *ftr*)) (* 6 *ftr*))
          (*factorial+ *ftr* 4))
  )
)

(test-group "Factorial±/memo"

  (test-group "Errors"
    (test-error (*factorial-/memo 'a 4))
    (test-error (*factorial+/memo 'a 4))
    (test-error (factorial-/memo 'a 4))
    (test-error (factorial+/memo 'a 4))
  )

  (test-group "Expects"
    (do ((i 0 (+ i 1)))
        ((< 5 i))
      (test (test-vnam *factorial-/memo *ftr* i)
            (*factorial- *ftr* i) (*factorial-/memo *ftr* i))
      (test (test-vnam *factorial+/memo *ftr* i)
            (*factorial+ *ftr* i) (*factorial+/memo *ftr* i)) )
  )
)

(test-group "Harmonic"
  (test-error (harmonic 'q))
  (test 25/12 (harmonic/baseline 4))
  (test (harmonic/baseline 4) (harmonic 4))
  (test-error (*harmonic/memo 'q))
  (test (*harmonic 4) (*harmonic/memo 4))
  (test-error (harmonic/memo 'q))
  (test (harmonic 4) (harmonic/memo 4))
)

(test-group "Random fix"
  (define n 1000)
  (test-assert-times "(positive? (fxrnd))" n (positive? (fxrnd)))
  (test-assert-times "(fx< (fxrnd 1024) 1024)" n (fx< (fxrnd 1024) 1024))
  (test-assert-times "(not (fx= (fxrnd) (fxrnd)))" n (not (fx= (fxrnd) (fxrnd))))
)

;;;

(test-end "Math Utils")

(test-exit)
