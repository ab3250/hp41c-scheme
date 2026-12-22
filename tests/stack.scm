;;;; tests/stack.scm -- tests for (hp41 stack)
;;;; hp41c-scheme v0.3.0 -- made by Claude AI

(import (scheme base)
        (test)
        (hp41 number)
        (hp41 stack))

;; "Press keys" on a stack, left to right.  A string is a number keyed
;; in; anything else is a procedure from stack to stack.
(define (press s . keys)
  (if (null? keys)
      s
      (apply press
             (if (string? (car keys))
                 (stack-push s (string->hp (car keys)))
                 ((car keys) s))
             (cdr keys))))

(define ENTER stack-enter)
(define CLX   stack-clear-x)
(define CLST  stack-clear)
(define SWAP  stack-swap)
(define RDN   stack-roll-down)
(define RUP   stack-roll-up)
(define LASTX stack-recall-last-x)
(define CHS   stack-change-sign)
(define (add s) (stack-apply-2 s hp+))
(define (sub s) (stack-apply-2 s hp-))
(define (mul s) (stack-apply-2 s hp*))
(define (div s) (stack-apply-2 s hp/))
(define (inv s) (stack-apply-1 s (lambda (x) (hp/ (string->hp "1") x))))

;; The levels as plain Scheme numbers, in the order X Y Z T.
(define (levels s)
  (map hp->exact (list (stack-x s) (stack-y s) (stack-z s) (stack-t s))))

(define (last-x s) (hp->exact (stack-last-x s)))

;; 1 2 3 4 keyed in: X is 4 and T is 1.
(define full (press empty-stack "1" ENTER "2" ENTER "3" ENTER "4"))

(test-group "stack lift"
  (test "starts empty" '(0 0 0 0) (levels empty-stack))
  (test "four numbers" '(4 3 2 1) (levels full))
  (test "a fifth pushes T out" '(5 4 3 2) (levels (press full "5")))
  (test "ENTER copies X" '(4 4 3 2) (levels (press full ENTER)))
  (test "ENTER turns lift off" '(9 4 3 2) (levels (press full ENTER "9")))
  (test "CLX turns lift off" '(9 3 2 1) (levels (press full CLX "9")))
  (test "a calculation turns lift on" '(9 7 2 1) (levels (press full add "9"))))

(test-group "rearranging"
  (test "X<>Y" '(3 4 2 1) (levels (press full SWAP)))
  (test "RDN" '(3 2 1 4) (levels (press full RDN)))
  (test "RDN four times" '(4 3 2 1) (levels (press full RDN RDN RDN RDN)))
  (test "R^" '(1 4 3 2) (levels (press full RUP)))
  (test "RDN then R^" '(4 3 2 1) (levels (press full RDN RUP)))
  (test "CLST" '(0 0 0 0) (levels (press full CLST)))
  (test "CLST keeps LASTx" 4 (last-x (press full add CLST))))

(test-group "calculating"
  (test "8 - 5" 3 (car (levels (press empty-stack "8" ENTER "5" sub))))
  (test "T is copied down" '(7 2 1 1) (levels (press full add)))
  (test "one-number function" '(1/4 3 2 1) (levels (press full inv)))
  (test "(3 + 4) * (5 + 6)" 77
        (car (levels (press empty-stack "3" ENTER "4" add "5" ENTER "6" add mul))))
  (test "constant in T" 1000
        (car (levels (press empty-stack "10" ENTER ENTER ENTER mul mul)))))

(test-group "LASTx"
  (test "saved by +" 4 (last-x (press full add)))
  (test "saved by 1/X" 4 (last-x (press full inv)))
  (test "undo a wrong +" 3 (car (levels (press full add LASTX sub))))
  (test "LASTX lifts the stack" '(4 7 2 1) (levels (press full add LASTX)))
  (test "CHS negates X" '(-4 3 2 1) (levels (press full CHS)))
  (test "CHS does not save it" 0 (last-x (press full CHS))))

(test-group "errors leave the stack alone"
  (let* ((before (press empty-stack "7" ENTER "0"))
         (message (guard (e ((hp-error? e) (hp-error-message e)))
                    (press before div))))
    (test "message" "DATA ERROR" message)
    (test "stack" '(0 7 0 0) (levels before))
    (test "LASTx" 0 (last-x before))))

(test-exit)
