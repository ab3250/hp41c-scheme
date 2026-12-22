
(module (s9fes char-canvas shape jpad)

(;export
  ;
  real-shape-jpad
  ;
  shape-jpad)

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

(: real-shape-jpad (  -> real-shape-plotter))
(: shape-jpad (  -> shape-plotter))

;; Private

(define (*canvas-draw-jpad cv rgn  )
  )

;; Public

(define ((real-shape-jpad  )) #!optional cv (x0 (fx/ w 2)) (y0 (fx/ h 2)))
  (if cv
      (begin
        (*canvas-draw-jpad cv (%rect x0 y0 w h)  )
        cv)
      (^real-info jpad  ) ) )

;;

(define ((shape-jpad  ) #!optional cv (x0 (floor (/ w 2))) (y0 (floor (/ h 2))))
  (if cv
      (begin
        (*canvas-draw-jpad cv (%rect-real cv (%rect x0 y0 w h))  )
        cv)
      (^virtual-info jpad  ) ) )

;;

(define (jpad-shape-size shp info)
  (let ((w (the integer (@info 0 info))) (h (the integer (@info 1 info))))
    (values w h) ) )

(register-shape-method 'jpad 'size jpad-shape-size)

) ;module (s9fes char-canvas shape jpad)
