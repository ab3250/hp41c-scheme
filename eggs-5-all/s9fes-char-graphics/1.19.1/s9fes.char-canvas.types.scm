
(define-type real (or integer float ratnum))  ;not complex
(define-type pathname string)

;; Canvas

;NOTE while 2x the size of a u32vector on 64-bit cpus the overhead is just
;not worth it
(define-type cmap (vector-of char))

(define-type char-canvas (struct char-canvas))

(define-type canvas (struct canvas))

;; Config

;FIXME plt-cfg needs a definition
(define-type plotter-configuration (vector-of (or false char)))
(define-type plotter-config-arg (or char plotter-configuration))

(define-type char-transform (#!rest char char fixnum fixnum -> char))

(define-type box-frame-chars (vector char char char char char char char char))

;; Region

(define-type rect-base vector)

;; rect < vector

(define-type rect (vector integer integer integer integer))

;; char-rect < rect

;of dubious utility since fixnum range is big
(define-type char-rect (vector fixnum fixnum fixnum fixnum))

#| ;NO - (struct 'wndw canvas rect) & (struct 'char-wndw canvas char-rect)
;; wndw < rect

(define-type wndw (vector integer integer integer integer canvas))

;; char-wndw < wndw( char-canvas char-rect )

(define-type char-wndw (vector fixnum fixnum fixnum fixnum canvas))
|#
