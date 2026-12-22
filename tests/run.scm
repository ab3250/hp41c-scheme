;;;; tests/run.scm -- tests for (hp41 number)
;;;; hp41c-scheme v0.2.0 -- made by Claude AI

(import (scheme base)
        (test)                  ; the CHICKEN test egg
        (hp41 number))

;; Shorthand: read text, apply an operation, show every digit.
(define (calc operation a b)
  (hp->string (operation (string->hp a) (string->hp b))))

;; Run a thunk and return the calculator error it raises, or #f.
(define (error-from thunk)
  (guard (e ((hp-error? e) (hp-error-message e)))
    (thunk)
    #f))

(test-group "storage"
  (test "mantissa of 1.5" 1500000000 (hp-mantissa (string->hp "1.5")))
  (test "exponent of 1.5" 0 (hp-exponent (string->hp "1.5")))
  (test "small number" "1.500000000e-3" (hp->string (string->hp ".0015")))
  (test "exact power of ten" "1.000000000e3" (hp->string (string->hp "1000")))
  (test "negative" "-4.200000000e1" (hp->string (string->hp "-42")))
  (test "minus zero is zero" 0 (hp-mantissa (string->hp "-0")))
  (test "round trip" 12345/100 (hp->exact (string->hp "123.45"))))

(test-group "rounding"
  (test "half goes up" "1.000000001e0" (hp->string (string->hp "1.0000000005")))
  (test "below half goes down" "1.000000000e0" (hp->string (string->hp "1.00000000049")))
  (test "negative half goes away from zero" "-1.000000001e0"
        (hp->string (string->hp "-1.0000000005")))
  (test "carry into the exponent" "1.000000000e1" (hp->string (string->hp "9.99999999996"))))

(test-group "arithmetic"
  (test "0.1 + 0.2 is exactly 0.3" "3.000000000e-1" (calc hp+ ".1" ".2"))
  (test "2 / 3" "6.666666667e-1" (calc hp/ "2" "3"))
  (test "1 / 3 * 3 is not 1" "9.999999999e-1"
        (hp->string (hp* (hp/ (string->hp "1") (string->hp "3")) (string->hp "3"))))
  (test "tiny addend is lost" "1.000000000e10" (calc hp+ "1e10" "1"))
  (test "5 - 8" "-3.000000000e0" (calc hp- "5" "8"))
  (test "negate" "-4.200000000e1" (hp->string (hp-negate (string->hp "42"))))
  (test "negate a negative" "4.200000000e1" (hp->string (hp-negate (string->hp "-42"))))
  (test "negate zero" 0 (hp-mantissa (hp-negate (string->hp "0")))))

(test-group "limits"
  (test "largest number" "9.999999999e99" (hp->string (string->hp "9.999999999e99")))
  (test "overflow" "OUT OF RANGE"
        (error-from (lambda () (calc hp* "1e60" "1e60"))))
  (test "rounding can overflow" "OUT OF RANGE"
        (error-from (lambda () (string->hp "9.9999999996e99"))))
  (test "underflow gives zero" "0.000000000e0" (calc hp* "1e-60" "1e-60"))
  (test "divide by zero" "DATA ERROR"
        (error-from (lambda () (calc hp/ "1" "0")))))

(test-group "comparison"
  (test-assert (hp=? (string->hp "1.50") (string->hp "15e-1")))
  (test-assert (hp<? (string->hp "-2") (string->hp "1")))
  (test-assert (not (hp<? (string->hp "1") (string->hp "1")))))

(test-group "bad text"
  (test #f (string->hp ""))
  (test #f (string->hp "."))
  (test #f (string->hp "1.2.3"))
  (test #f (string->hp "1/3"))
  (test #f (string->hp "1e"))
  (test #f (string->hp "e5"))
  (test #f (string->hp "+-1"))
  (test #f (string->hp " 1"))
  (test #f (string->hp "1e100")))

(test-group "good text"
  (test "point first" "5.000000000e-1" (hp->string (string->hp ".5")))
  (test "point last" "5.000000000e0" (hp->string (string->hp "5.")))
  (test "every part" "-1.250000000e-7" (hp->string (string->hp "-12.5E-08")))
  (test "plus signs" "2.000000000e3" (hp->string (string->hp "+2e+3"))))

(test-exit)
