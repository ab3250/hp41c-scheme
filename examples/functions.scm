;;;; examples/functions.scm -- functions written in Scheme
;;;; hp41c-scheme v0.4.0 -- made by Claude AI
;;;
;;; Load with:  load examples/functions.scm

(import (scheme base)
        (scheme inexact)
        (hp41 number)
        (hp41 stack)
        (hp41 user))

;; A constant: pushes a number.
(add-constant 'pi (* 4 (atan 1)))

;; One number in, one out.  Any Scheme procedure will do.
(add-one-number 'sqrt sqrt)

(add-one-number 'fact
  (lambda (x)
    (if (and (integer? x) (<= 0 x 100))
        (let loop ((n x) (product 1))
          (if (zero? n)
              product
              (loop (- n 1) (* product n))))
        (fail "DATA ERROR"))))

;; Two numbers in, one out.  Y comes first.
(add-two-number 'hypot
  (lambda (y x) (sqrt (+ (* y y) (* x x)))))

;; The whole stack.  % keeps Y, so add-two-number doesn't fit.
(add-stack-function '%
  (lambda (s)
    (stack-apply-1 s
      (lambda (x) (hp/ (hp* (stack-y s) x) (string->hp "100"))))))
