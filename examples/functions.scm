;;;; examples/functions.scm -- functions written in Scheme
;;;; hp41c-scheme v1.0.0 -- made by Claude AI
;;;
;;; Load with:  load examples/functions.scm

(import (scheme base)
        (scheme inexact)
        (hp41 number)
        (hp41 stack)
        (hp41 user))

;; A constant: pushes a number.  This is the golden ratio.
(add-constant 'phi (/ (+ 1 (sqrt 5)) 2))

;; One number in, one out.  Any Scheme procedure will do.
(add-one-number 'cuberoot
  (lambda (x)
    (if (negative? x)
        (- (expt (- x) 1/3))
        (expt x 1/3))))

(add-one-number 'fact
  (lambda (x)
    (if (and (integer? x) (<= 0 x 100))
        (let loop ((n x) (product 1))
          (if (zero? n)
              product
              (loop (- n 1) (* product n))))
        (fail "DATA ERROR"))))

;; pi comes from (hp41 user).  Volume of a ball from its radius.
(add-one-number 'ball
  (lambda (r) (* 4/3 pi r r r)))

;; Two numbers in, one out.  Y comes first.
(add-two-number 'hypot
  (lambda (y x) (sqrt (+ (* y y) (* x x)))))

;; The whole stack.  This keeps Y, so add-two-number doesn't fit:
;; 100 enter 10 more leaves 100 in Y and 110 in X.
(add-stack-function 'more
  (lambda (s)
    (stack-apply-1 s
      (lambda (x)
        (hp+ (stack-y s)
             (hp/ (hp* (stack-y s) x) (string->hp "100")))))))
