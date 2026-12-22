(define-library (hascheme control)
  (import (hascheme eager) (hascheme case-lambda)
          (rename (hascheme base)
                  (if if*)
                  (cond cond*)
                  (and and*)
                  (or or*)))
  (export if cond and or when unless)
  (begin
    (define if
      (case-lambda
        ((x y) (if* (! x) y #f))
        ((x y z) (if* (! x) y z))))
    (define cond
      (case-lambda
        (() #f)
        ((x) x)
        ((x y) (if x y))
        ((x y . rest) (if x y (apply cond rest)))))
    (define and
      (case-lambda
        (() #t)
        ((x) x)
        ((x . y) (if x (apply and y) #f))))
    (define or
      (case-lambda
        (() #f)
        ((x) x)
        ((x . y) (if x x (apply or y)))))
    (define (when pred . subsequent)
      (if pred (apply seq subsequent)))
    (define (unless pred . subsequent)
      (if (not pred) (apply seq subsequent)))))