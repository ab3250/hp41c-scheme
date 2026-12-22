
(module (s9fes char-canvas shape hgroup)

(;export
  ;
  real-shape-hgroup
  ;
  shape-hgroup)

(import scheme utf8)
(import (chicken base))
(import (chicken fixnum))
(import (chicken type))
(import record-variants)
(import (s9fes char-canvas)
        (s9fes char-canvas rect)
        (s9fes char-canvas shape shape))

(include-relative "s9fes.char-canvas.types")
(include-relative "s9fes.char-canvas.inlines")

(: real-shape-hgroup (  -> real-shape-plotter))
(: shape-hgroup (  -> shape-plotter))

;; Private

(define (*canvas-draw-hgroup cv rgn  )
  )

;; Public

(define ((real-shape-hgroup  )) #!optional cv (x0 (fx/ w 2)) (y0 (fx/ h 2)))
  (if cv
      (begin
        (*canvas-draw-hgroup cv (%rect x0 y0 w h)  )
        cv)
      (^real-info hgroup  ) ) )

;;

(define ((shape-hgroup  ) #!optional cv (x0 (floor (/ w 2))) (y0 (floor (/ h 2))))
  (if cv
      (begin
        (*canvas-draw-hgroup cv (%rect-real cv (%rect x0 y0 w h))  )
        cv)
      (^virtual-info hgroup  ) ) )

;;

(define (hgroup-shape-size shp info)
  (let ((w (the integer (@info 0 info))) (h (the integer (@info 1 info))))
    (values w h) ) )

(register-shape-method 'hgroup 'size hgroup-shape-size)

) ;module (s9fes char-canvas shape hgroup)
