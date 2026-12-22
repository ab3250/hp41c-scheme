(define (=eps~ eps x)
  (unless (and (number? x) (real? eps))
    (error '=eps~ "invalid inputs" x eps))
  (lambda-matcher (dict input)
    (cond
      ((not (number? input)) (fail))
      ((< (magnitude (- x input)) eps) dict)
      (else (fail)))))

(define rect~
  (matcher-wrapper (number? real-part imag-part)))
(define polar~
  (matcher-wrapper (number? magnitude angle)))

