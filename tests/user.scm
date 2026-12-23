;;;; tests/user.scm -- ALPHA, XEQ, ASN and USER mode
;;;; hp41c-scheme v1.1.0 -- made by Claude AI

(import (scheme base)
        (test)
        (hp41 machine)
        (hp41 calc)
        (hp41 loader)
        (hp41 terminal))

(define start (load-functions new-calc "examples/functions.txt"))

;; Press keys.  A string stands for its letters, one after another.
(define (press c . keys)
  (cond ((null? keys) c)
        ((string? (car keys))
         (apply press c (append (string->list (car keys)) (cdr keys))))
        (else (apply press (calc-press c (car keys)) (cdr keys)))))
(define (keys . keys) (calc-display (apply press start keys)))
(define (line . lines)
  (let loop ((c start) (lines lines))
    (if (null? lines)
        (calc-display c)
        (loop (press-line c (car lines)) (cdr lines)))))

(test-group "XEQ"
  (test "XEQ __" (keys 'xeq))
  (test "XEQ _" (keys 'xeq 'alpha))
  (test "XEQ CUB_" (keys 'xeq 'alpha "CUB"))
  (test "loaded function" "8.0000" (keys #\2 'xeq 'alpha "CUBE" 'alpha))
  (test "built-in function" "0.5000" (keys #\3 #\0 'xeq 'alpha "SIN" 'alpha))
  (test "one that asks" "FIX _" (keys 'xeq 'alpha "FIX" 'alpha))
  (test "unknown" "NONEXISTENT" (keys 'xeq 'alpha "NOPE" 'alpha))
  (test "back removes a letter" "XEQ CU_" (keys 'xeq 'alpha "CUB" 'back))
  (test "back out of ALPHA" "XEQ __" (keys 'xeq 'alpha 'back))
  (test "back cancels" "2.0000" (keys #\2 'xeq 'back))
  (test "empty name cancels" "2.0000" (keys #\2 'xeq 'alpha 'alpha))
  (test "other keys wait" "XEQ __" (keys 'xeq 'sin 'user))
  (test "digits are for labels" "XEQ 0_" (keys 'xeq #\0)))

(define assigned (press start 'asn 'alpha "CUBE" 'alpha 'ln))

(test-group "ASN and USER"
  (test "ASN CUBE _" (keys 'asn 'alpha "CUBE" 'alpha))
  (test "unknown" "NONEXISTENT" (keys 'asn 'alpha "NOPE" 'alpha))
  (test "not in USER mode" "0.6931" (calc-display (press assigned #\2 'ln)))
  (test "in USER mode" "8.0000" (calc-display (press assigned 'user #\2 'ln)))
  (test "other keys are normal" "0.3010"
        (calc-display (press assigned 'user #\2 'log)))
  (test "USER off again" "0.6931"
        (calc-display (press assigned 'user 'user #\2 'ln)))
  (test "USER keeps the number being typed" "23"
        (keys #\2 'user #\3))
  (test "replaced" 'area
        (calc-assigned (press assigned 'asn 'alpha "AREA" 'alpha 'ln) 'ln))
  (test "cleared" #f
        (calc-assigned (press assigned 'asn 'alpha 'alpha 'ln) 'ln))
  (test "a digit key" "8.0000"
        (calc-display (press start 'asn 'alpha "CUBE" 'alpha #\7
                             'user #\2 #\7)))
  (test "digits still answer STO" "2.0000"
        (calc-display (press start 'asn 'alpha "CUBE" 'alpha #\7
                             'user #\2 'sto #\0 #\7)))
  (test "a function that asks" "SCI _"
        (calc-display (press start 'asn 'alpha "SCI" 'alpha 'tan 'user 'tan)))
  (test "mode keys can't be assigned" "ASN CUBE _"
        (keys 'asn 'alpha "CUBE" 'alpha 'user 'alpha))
  (test "back cancels" #f
        (calc-assigned (press start 'asn 'alpha "CUBE" 'alpha 'back) 'back))
  (test "errors keep assignments" 'cube
        (calc-assigned (press assigned #\1 'enter #\0 '/) 'ln)))

(test-group "ALPHA"
  (test "HI_" (keys 'alpha "HI"))
  (test "X comes back" "5.0000" (keys #\5 'alpha "HI" 'alpha))
  (test "digits are letters here" "R2_" (keys 'alpha "R2"))
  (test "back" "H_" (keys 'alpha "HI" 'back))
  (test "clear" "_" (keys 'alpha "HI" 'clx))
  (test "AVIEW" "HI" (keys 'alpha "HI" 'alpha 'aview))
  (test "a new text replaces the old" "B_" (keys 'alpha "A" 'alpha 'alpha "B"))
  (test "back first keeps it" "ABC_"
        (keys 'alpha "ABX" 'alpha 'alpha 'back "C"))
  (test "24 letters at most" "BCDEFGHIJKLMNOPQRSTUVWXY"
        (machine-alpha
         (calc-machine (press start 'alpha "ABCDEFGHIJKLMNOPQRSTUVWXY"))))
  (test "ARCL" "X=5.0000"
        (keys #\5 'alpha "X=" 'alpha 'arcl 'x 'aview))
  (test "CLA" "" (keys 'alpha "HI" 'alpha 'cla 'aview)))

(test-group "terminal words"
  (test "xeq" "8.0000" (line "2 xeq cube"))
  (test "asn and user" "8.0000" (line "asn cube ln user 2 ln"))
  (test "asn a digit" 'cube
        (calc-assigned (press-line start "asn cube 7") #\7))
  (test "clear a key" "0.6931" (line "asn cube ln asn \"\" ln user 2 ln"))
  (test "no such key" "NONEXISTENT" (line "asn cube nokey"))
  (test "alpha text" "Hello there" (line "alpha Hello there" "aview"))
  (test "running a name" "8.0000" (calc-display
                                   (calc-run (press start #\2) 'cube))))

(test-exit)
