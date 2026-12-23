;;;; tests/calc.scm -- tests for (hp41 display), (hp41 calc), (hp41 terminal)
;;;; hp41c-scheme v0.8.0 -- made by Claude AI

(import (scheme base)
        (test)
        (hp41 number)
        (hp41 stack)
        (hp41 display)
        (hp41 calc)
        (hp41 terminal))

;; Show every digit and no commas, so that results are easy to compare.
(define plain-calc
  (calc-press (calc-answer (calc-press new-calc 'cf) "29") 'all))

(define (press c . keys)
  (if (null? keys)
      c
      (apply press (calc-press c (car keys)) (cdr keys))))

(define (shown . keys) (calc-display (apply press plain-calc keys)))
(define (value c) (hp->exact (stack-x (calc-stack c))))
(define (y-value c) (hp->exact (stack-y (calc-stack c))))
(define (line text) (press-line plain-calc text))

(test-group "display"
  (define (show text) (hp->display (string->hp text) 'all 0))
  (test "0" (show "0"))
  (test "12.5" (show "12.5"))
  (test "-150" (show "-150"))
  (test "9999999999" (show "9999999999"))
  (test "1 E10" (show "1e10"))
  (test "0.025" (show ".025"))
  (test "0.3333333333" (show ".3333333333"))
  (test "3.333333333 E-2" (show ".03333333333"))
  (test "-1.25 E-20" (show "-1.25e-20")))

(test-group "typing a number"
  (test "digits appear as typed" "1.50" (shown #\1 #\. #\5 #\0))
  (test "X follows along" 3/2 (value (press plain-calc #\1 #\. #\5 #\0)))
  (test "second point ignored" "1.5" (shown #\1 #\. #\5 #\.))
  (test "eleventh digit ignored" "1234567890"
        (shown #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9 #\0 #\1))
  (test "chs while typing" "-12" (shown #\1 'chs #\2))
  (test "exponent" "2 E-5" (shown #\2 'eex #\5 'chs))
  (test "exponent value" 1/50000 (value (press plain-calc #\2 'eex #\5 'chs)))
  (test "two-digit exponent value" (* 2 (expt 10 50))
        (value (press plain-calc #\2 'eex #\5 #\0)))
  (test "unfinished exponent" 2 (value (press plain-calc #\2 'eex)))
  (test "back in the exponent" 200000
        (value (press plain-calc #\2 'eex #\5 #\0 'back)))
  (test "briefly too big is fine" (* 9999 (expt 10 -97))
        (value (press plain-calc #\9 #\9 #\9 #\9 'eex #\9 #\7 'chs)))
  (test "still too big when finished" "OUT OF RANGE"
        (shown #\9 #\9 #\9 #\9 'eex #\9 #\7 'enter))
  (test "third exponent digit ignored" "2 E12" (shown #\2 'eex #\1 #\2 #\3))
  (test "eex alone is 1" "1 E" (shown 'eex))
  (test "lone point is zero" 0 (value (press plain-calc #\.))))

(test-group "back"
  (test "removes a digit" "1" (shown #\1 #\2 'back))
  (test "removes the exponent mark" "1" (shown #\1 'eex 'back))
  (test "last digit clears X" "0" (shown #\1 'back))
  (test "then the next number replaces X" '(9 5)
        (let ((c (press plain-calc #\5 'enter #\1 'back #\9)))
          (list (value c) (y-value c))))
  (test "after a result it is CLX" "0" (shown #\2 'enter #\3 '+ 'back)))

(test-group "functions"
  (test "3 enter 4 +" "7" (shown #\3 'enter #\4 '+))
  (test "result is lifted" "14" (shown #\3 'enter #\4 '+ #\2 '*))
  (test "chs on a result" "-7" (shown #\3 'enter #\4 '+ 'chs))
  (test "unknown key" "NONEXISTENT" (shown 'foo)))

(test-group "errors"
  (let ((c (press plain-calc #\7 'enter #\0 '/)))
    (test "message" "DATA ERROR" (calc-display c))
    (test "stack kept" '(0 7) (list (value c) (y-value c)))
    (test "back clears only the message" "0" (calc-display (press c 'back)))
    (test "stack still there" 7 (y-value (press c 'back)))
    (test "any other key works at once" "7" (calc-display (press c '+)))))

(test-group "terminal words"
  (test "no enter needed between numbers" 7 (value (line "3 4 +")))
  (test "enter works too" 7 (value (line "3 enter 4 +")))
  (test "enter then a new line" 7
        (value (press-line (calc-press (line "3") 'enter) "4 +")))
  (test "negative numbers" -1/50000 (value (line "-2e-5")))
  (test "minus is subtract" 3 (value (line "8 5 -")))
  (test "capitals" 7 (value (line "3 ENTER 4 +")))
  (test "stops at an error" "DATA ERROR" (calc-display (line "1 0 / 5 +")))
  (test "too big to type" "OUT OF RANGE" (calc-display (line "9999999999e99")))
  (test "too big, then more words" "OUT OF RANGE"
        (calc-display (line "9999999999e99 5 +")))
  (test "nonsense" "NONEXISTENT" (calc-display (line "hello"))))

(test-exit)
