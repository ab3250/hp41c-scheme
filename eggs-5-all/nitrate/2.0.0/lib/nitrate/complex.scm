(define (=eps~ eps x)
  (unless (and (number? x) (real? eps))
    (error '=eps~ "invalid inputs" x eps))
  (lambda (dict dyn input)
    (and (number? input)
         (< (magnitude (- x input)) eps)
         dict)))

(define rect~
  (matcher-wrapper (number? real-part imag-part)))
(define polar~
  (matcher-wrapper (number? magnitude angle)))

