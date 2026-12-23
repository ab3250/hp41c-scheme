;;;; tests/memory.scm -- registers, flags, formats and statistics
;;;; hp41c-scheme v1.2.0 -- made by Claude AI

(import (scheme base)
        (test)
        (hp41 calc)
        (hp41 terminal))

(define (shown text) (calc-display (press-line new-calc text)))

;; Single key presses, as the window sends them.
(define (press c . keys)
  (if (null? keys)
      c
      (apply press (calc-press c (car keys)) (cdr keys))))
(define (keys . keys) (calc-display (apply press new-calc keys)))

(test-group "FIX"
  (test "starts in FIX 4" "0.0000" (shown ""))
  (test "1,234.5000" (shown "1234.5"))
  (test "0.6667" (shown "2 3 /"))
  (test "-0.67" (shown "fix 2 -2 3 /"))
  (test "3." (shown "fix 0 2.5"))
  (test "0.333333333" (shown "fix 9 1 3 /"))
  (test "ten digits at most" "123,456,789.1" (shown "123456789.12"))
  (test "1,234,567,890." (shown "1234567890"))
  (test "too big" "1.2346 E10" (shown "12345678901"))
  (test "long numbers are rounded" "1.234567890 E-6"
        (shown "sci 9 0.00000123456789012"))
  (test "too small" "1.2300 E-7" (shown "1.23e-7"))
  (test "just big enough" "0.0001" (shown "0.00005"))
  (test "rounds up a digit" "10.00" (shown "fix 2 9.999"))
  (test "X is not changed" "2.0000" (shown "fix 0 2 3 / 3 * fix 4")))

(test-group "SCI and ENG"
  (test "1.235 E4" (shown "sci 3 12345"))
  (test "0.00 E0" (shown "sci 2 0"))
  (test "1.0 E3" (shown "sci 1 999.9"))
  (test "SCI 0" "1 E3" (shown "sci 0 999.9"))
  (test "12.3 E3" (shown "eng 2 12345"))
  (test "123 E0" (shown "eng 2 123"))
  (test "pads with zeros" "100 E-6" (shown "eng 0 1e-4"))
  (test "1.00 E6" (shown "eng 2 999999")))

(test-group "ALL and punctuation"
  (test "0.6666666667" (shown "all 2 3 /"))
  (test "commas while typing" "1,234,567" (keys #\1 #\2 #\3 #\4 #\5 #\6 #\7))
  (test "no commas" "1234567.000" (shown "cf 29 1234567"))
  (test "no point left over" "3" (shown "cf 29 fix 0 3"))
  (test "European" "1.234,5000" (shown "cf 28 1234.5")))

(test-group "registers"
  (test "5.0000" (shown "5 sto 1 clst rcl 1"))
  (test "empty register" "0.0000" (shown "7 rcl 42"))
  (test "RCL lifts" "7.0000" (shown "5 sto 1 7 rcl 1 x<>y"))
  (test "STO keeps X" "5.0000" (shown "5 sto 1"))
  (test "ST+" "8.0000" (shown "5 sto 1 3 sto + 1 rcl 1"))
  (test "ST- in one word" "2.0000" (shown "5 sto 1 3 st- 1 rcl 1"))
  (test "ST*" "15.0000" (shown "5 sto 1 3 sto * 1 rcl 1"))
  (test "ST/ by zero" "DATA ERROR" (shown "5 sto 1 0 sto / 1"))
  (test "and the register is kept" "5.0000"
        (calc-display
         (press-line (press-line new-calc "5 sto 1 0 sto / 1") "rcl 1")))
  (test "RCL Y" "3.0000" (shown "3 4 rcl y"))
  (test "STO into LASTx" "9.0000" (shown "9 sto l 0 lastx"))
  (test "ST+ X doubles it" "8.0000" (shown "4 sto + x"))
  (test "CLRG" "0.0000" (shown "5 sto 1 clrg rcl 1"))
  (test "VIEW" "5.0000" (shown "5 sto 1 7 view 1"))
  (test "VIEW leaves X alone" "7.0000"
        (calc-display (press (press-line new-calc "5 sto 1 7 view 1") 'back)))
  (test "a word that is no place" "NONEXISTENT" (shown "5 sto hello"))
  (test "too many digits" "NONEXISTENT" (shown "5 sto 100")))

(test-group "prompts, key by key"
  (test "STO __" (keys #\5 'sto))
  (test "STO 0_" (keys #\5 'sto #\0))
  (test "ST+ __" (keys #\5 'sto '+))
  (test "STO ST _" (keys #\5 'sto #\.))
  (test "FIX _" (keys 'fix))
  (test "5.0000" (keys #\5 'sto #\0 #\1))
  (test "5.00" (keys #\5 'fix #\2))
  (test "back removes a digit" "STO __" (keys 'sto #\0 'back))
  (test "back cancels" "5.0000" (keys #\5 'sto 'back))
  (test "back leaves ST" "STO __" (keys 'sto #\. 'back))
  (test "other keys are ignored" "STO __" (keys 'sto 'sin 'enter 'eex))
  (test "no letters for FIX" "FIX _" (keys 'fix 'x #\.))
  (test "letter" "3.0000" (keys #\3 'enter #\4 'rcl #\. 'y))
  (test "next number lifts" "6.0000" (keys #\5 'sto #\0 #\1 #\1 '+)))

(test-group "flags"
  (test "NO" (shown "fs? 5"))
  (test "YES" (shown "sf 5 fs? 5"))
  (test "NO" (shown "sf 5 cf 5 fs? 5"))
  (test "YES" (shown "fc? 5"))
  (test "system flag, look" "NO" (shown "fs? 55"))
  (test "system flag, change" "NONEXISTENT" (shown "sf 30"))
  (test "no such flag" "NONEXISTENT" (shown "fs? 56"))
  (test "any key clears it" "3" (calc-display
                                 (press (press-line new-calc "fs? 5") #\3))))

;; Points (x, y): (1, 2), (2, 4), (3, 9)
(define points "2 enter 1 s+ 4 enter 2 s+ 9 enter 3 s+ ")
(test-group "statistics"
  (test "shows the count" "3.0000" (shown points))
  (test "count is replaced" "7.0000" (shown (string-append points "7")))
  (test "mean of x" "2.0000" (shown (string-append points "mean")))
  (test "mean of y" "5.0000" (shown (string-append points "mean x<>y")))
  (test "sdev of x" "1.0000" (shown (string-append points "sdev")))
  (test "sdev of y" "3.6056" (shown (string-append points "sdev x<>y")))
  (test "sum of xy" "37.0000" (shown (string-append points "rcl 15")))
  (test "S- takes one away" "1.5000"
        (shown (string-append points "9 enter 3 s- mean")))
  (test "LASTx" "3.0000" (shown (string-append points "lastx")))
  (test "nothing to average" "DATA ERROR"
        (shown (string-append points "cls mean"))))

(test-exit)
