;;;; tests/math.scm -- tests for (hp41 math) and its keys
;;;; hp41c-scheme v0.9.0 -- made by Claude AI

(import (scheme base)
        (test)
        (hp41 calc)
        (hp41 terminal))

;; Show every digit and no commas, so that results are easy to compare.
(define plain-calc
  (calc-press (calc-answer (calc-press new-calc 'cf) "29") 'all))

(define (shown text) (calc-display (press-line plain-calc text)))

(test-group "roots and powers"
  (test "1.414213562" (shown "2 sqrt"))
  (test "DATA ERROR" (shown "-2 sqrt"))
  (test "1024" (shown "2 10 y^x"))
  (test "1.414213562" (shown "2 .5 y^x"))
  (test "-0.125" (shown "-2 -3 y^x"))
  (test "DATA ERROR" (shown "-2 .5 y^x"))
  (test "DATA ERROR" (shown "0 0 y^x"))
  (test "compound interest" "2.718281815" (shown "1.00000001 1e8 y^x"))
  (test "OUT OF RANGE" (shown "9e99 9e99 y^x"))
  (test "0" (shown ".5 9e99 y^x")))

(test-group "whole numbers"
  (test "-3" (shown "-3.7 int"))
  (test "-0.7" (shown "-3.7 frc"))
  (test "3.7" (shown "-3.7 abs"))
  (test "1" (shown "10 3 mod"))
  (test "2" (shown "-10 3 mod"))
  (test "MOD 0" "10" (shown "10 0 mod")))

(test-group "logarithms"
  (test "0.6931471806" (shown "2 ln"))
  (test "3" (shown "1000 log"))
  (test "-99" (shown "1e-99 log"))
  (test "very close to 1" "9.999999995 E-10" (shown "1.000000001 ln"))
  (test "DATA ERROR" (shown "0 ln"))
  (test "2.718281828" (shown "1 e^x"))
  (test "0" (shown "-9e99 e^x"))
  (test "OUT OF RANGE" (shown "9e99 e^x"))
  (test "0.001" (shown "-3 10^x"))
  (test "OUT OF RANGE" (shown "100 10^x")))

(test-group "angles"
  (test "0.5" (shown "30 sin"))
  (test "0" (shown "180 sin"))
  (test "0" (shown "90 cos"))
  (test "0.5" (shown "-300 cos"))
  (test "1" (shown "45 tan"))
  (test "DATA ERROR" (shown "90 tan"))
  (test "huge angle" "-0.984807753" (shown "1e10 sin"))
  (test "30" (shown ".5 asin"))
  (test "60" (shown ".5 acos"))
  (test "180" (shown "-1 acos"))
  (test "45" (shown "1 atan"))
  (test "DATA ERROR" (shown "2 asin")))

(test-group "the rest"
  (test "3.141592654" (shown "pi"))
  (test "% keeps Y" "55" (shown "50 10 % +"))
  (test "P-R gives x" "4.330127019" (shown "30 5 p-r"))
  (test "P-R gives y" "2.5" (shown "30 5 p-r x<>y"))
  (test "R-P gives the radius" "5" (shown "4 3 r-p"))
  (test "R-P gives the angle" "53.13010235" (shown "4 3 r-p x<>y"))
  (test "LASTx" "5" (shown "30 5 p-r lastx")))

(test-exit)
