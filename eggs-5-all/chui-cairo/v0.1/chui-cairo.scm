;;; chui-cairo: Cairo drawing conveniences for chui canvas widgets.
;;;
;;; Backends (chui-sdl2) hand the canvas draw callback a live cairo_t, but
;;; the boilerplate around it — color setup, text, offscreen cache layers,
;;; camera transforms, PNG sprites — is identical across every app that
;;; uses a canvas.  This egg collects that shared code so apps (gdpwars,
;;; terrain-maker, ...) stop re-implementing it per project.
;;;
;;;   color    : set-color?  / set-color-alpha!
;;;   shapes   : line! / box! / rect! / hex-color / set-dash!
;;;   scoped   : with-color / with-dash  (cairo save/restore wrappers)
;;;   text     : draw-text / text-width
;;;   layers   : make-layer / layer-valid? / layer-draw! /
;;;              blit-layer! / layer-destroy!
;;;   camera   : with-camera
;;;   sprites  : make-sprite / sprite-width / sprite-height / draw-sprite
;;;
;;; Color vectors follow the `colors` egg convention: #.(r g b) floats in
;;; [0 1].  A context is any cairo_t (`cr`).  All functions take the cr
;;; (or a layer) explicitly — no global state.

(module chui-cairo *

(import scheme
        chicken.base
        chicken.bitwise
        (srfi 4)
        (prefix cairo cairo:))

;;; ------------------------------------------------------------------ color

(define (set-color! cr col)
  "Set the cairo source color from a #.(r g b) colors-egg vector."
  (cairo:cairo-set-source-rgb cr
                              (vector-ref col 0)
                              (vector-ref col 1)
                              (vector-ref col 2)))

(define (set-color-alpha! cr col alpha)
  "Set the cairo source color with an explicit alpha in [0 1]."
  (cairo:cairo-set-source-rgba cr
                               (vector-ref col 0)
                               (vector-ref col 1)
                               (vector-ref col 2)
                               alpha))

;;; ------------------------------------------------------------------ shapes
;;;
;;; Chart-drawing primitives: the subset of cairo that Gantt/canvas apps
;;; (ftfplan's boxes.scm / viewer.scm) actually use.  Names track the old
;;; canvas-draw API so porting a draw call is a mechanical rename:
;;;
;;;   (canvas-line! cnv x1 y1 x2 y2)       -> (line! cr x1 y1 x2 y2)
;;;   (canvas-box! cnv x y w h)            -> (box! cr x y w h)      [filled]
;;;   (canvas-rectangle! cnv x y w h)      -> (rect! cr x y w h)     [stroke]
;;;   (canvas-foreground-set! cnv 0xRRGGBB)-> (set-color! cr (hex-color c))
;;;   (canvas-line-style-set! cnv 'dashed) -> (set-dash! cr 'dashed)
;;;
;;; Unlike canvas-draw, color and dash live on cairo's graphics-state
;;; stack.  Do NOT read the old value and restore it by hand at every
;;; draw site (the origcolor/prev-style idiom in boxes.scm); wrap the
;;; affected draws in with-color / with-dash instead.

(define (line! cr x1 y1 x2 y2)
  "Stroke a straight line from (x1 y1) to (x2 y2) using the current
     source color, dash pattern and line width."
  (cairo:cairo-move-to cr x1 y1)
  (cairo:cairo-line-to cr x2 y2)
  (cairo:cairo-stroke cr))

(define (box! cr x y w h)
  "Draw a FILLED rectangle at (x y) size (w h) -- canvas-box! semantics."
  (cairo:cairo-rectangle cr x y w h)
  (cairo:cairo-fill cr))

(define (rect! cr x y w h)
  "Stroke a rectangle outline at (x y) size (w h) -- canvas-rectangle!
     semantics."
  (cairo:cairo-rectangle cr x y w h)
  (cairo:cairo-stroke cr))

(define (hex-color n)
  "Convert a 0xRRGGBB integer (the canvas-draw color convention) to the
     #.(r g b) colors-egg vector that set-color! expects."
  (vector (/ (bitwise-and (arithmetic-shift n -16) #xff) 255.0)
          (/ (bitwise-and (arithmetic-shift n -8) #xff) 255.0)
          (/ (bitwise-and n #xff) 255.0)))

(define (set-dash! cr style)
  "Set the stroke dash pattern: 'solid, 'dashed, 'dotted, or a list of
     alternating on/off lengths in user-space units.  Prefer with-dash
     over calling this and restoring the pattern by hand.
     (cairo egg quirk: cairo-set-dash wants an f64vector + element count,
     not a plain list.)"
  (let ((pattern
         (case style
           ((solid) '())
           ((dashed) '(4.0 3.0))
           ((dotted) '(1.0 2.0))
           (else style))))
    (cairo:cairo-set-dash cr
                          (list->f64vector (map exact->inexact pattern))
                          (length pattern)
                          0.0)))

;;; with-color / with-dash: scoped graphics-state changes, replacing the
;;; read-set-restore idiom.  Nest freely; the body's value is returned.

(define-syntax with-color
  (syntax-rules ()
    ((_ cr col body ...)
     (begin
       (cairo:cairo-save cr)
       (set-color! cr col)
       (let ((%result (begin body ...)))
         (cairo:cairo-restore cr)
         %result)))))

(define-syntax with-dash
  (syntax-rules ()
    ((_ cr style body ...)
     (begin
       (cairo:cairo-save cr)
       (set-dash! cr style)
       (let ((%result (begin body ...)))
         (cairo:cairo-restore cr)
         %result)))))

;;; -------------------------------------------------------------------- text

(define (draw-text cr text x y size face #!optional (color #f))
  "Draw `text` at (x y) using font `face` at `size` pt.
     When `color` (a #.(r g b) vector) is given, the source is set first."
  (when color (set-color! cr color))
  (cairo:cairo-select-font-face cr
                               face
                               cairo:CAIRO_FONT_SLANT_NORMAL
                               cairo:CAIRO_FONT_WEIGHT_NORMAL)
  (cairo:cairo-set-font-size cr size)
  (cairo:cairo-move-to cr x y)
  (cairo:cairo-show-text cr text)
  (cairo:cairo-stroke cr))

(define (text-width cr text face #!optional (size 12.0))
  "Horizontal advance (pt) of `text`, for centering and sizing."
  (cairo:cairo-select-font-face cr
                               face
                               cairo:CAIRO_FONT_SLANT_NORMAL
                               cairo:CAIRO_FONT_WEIGHT_NORMAL)
  (cairo:cairo-set-font-size cr size)
  (let ((ext (cairo:make-cairo-text-extents-type)))
    (begin
      (cairo:cairo-text-extents cr text ext)
      (cairo:cairo-text-extents-x-advance ext))))

;;; ------------------------------------------------------------------ layers
;;;
;;; Offscreen cache surface — the pattern terrain-maker uses for its topo
;;; and trees layers (render-topo-surface / render-trees-surface).
;;;
;;; A `layer` is a 3-vector (#(w h surface)).  Typical app usage:
;;;
;;;   *topo* (global, created with make-layer)
;;;   (set! *topo-dirty* #t)                     ;; invalidate
;;;   ... in draw callback:
;;;   (unless *topo-dirty*
;;;     (when (layer-valid? *topo* w h)
;;;       (blit-layer! cr *topo*)))
;;;
;;;   (define (render-layer! layer draw-fn)       ;; fill/re-draw content
;;;     (let ((ctx (cairo:cairo-create (vector-ref layer 2))))
;;;       (begin (draw-fn ctx) (cairo:cairo-destroy ctx))))

(define (make-layer w h)
  "Create an ARGB32 offscreen image-surface layer of size (w h)."
  (vector w h (cairo:cairo-image-surface-create 0 w h)))

(define (layer-invalidated-by-resize? layer new-w new-h)
  "Does the layer need recreating for (new-w new-h)?"
  (or (not layer)
      (not (= (vector-ref layer 0) new-w))
      (not (= (vector-ref layer 1) new-h))))

(define (layer-valid? layer w h)
  "True if `layer` exists and matches the current canvas size (w h)."
  (not (layer-invalidated-by-resize? layer w h)))

(define (layer-destroy layer)
  "Destroy the cairo surface backing `layer` (frees it; returns #f)."
  (when layer (cairo:cairo-surface-destroy (vector-ref layer 2)))
  #f)

(define (layer-draw! layer draw-fn)
  "Render into the layer: `draw-fn` gets the layer's own cairo context.
     The context is closed automatically."
  (let ((ctx (cairo:cairo-create (vector-ref layer 2))))
    (begin
      (draw-fn ctx)
      (cairo:cairo-destroy ctx))))

(define (blit-layer! cr layer dx dy)
  "Paint the layer onto `cr` with its origin at (dx dy)."
  (cairo:cairo-translate cr dx dy)
  (begin
    (cairo:cairo-set-source-surface cr (vector-ref layer 2) 0.0 0.0)
    (cairo:cairo-paint cr)
    (cairo:cairo-translate cr (- dx) (- dy))))

;;; ------------------------------------------------------------------ camera

(define (with-camera cr tx ty scale body)
  "Run `body` under a camera transform: translate by (tx ty), then uniform
     `scale`.  The transform is saved/restored (cairo save/restore), so
     `body` should not assume anything about the outer state."
  (cairo:cairo-save cr)
  (begin
    (cairo:cairo-translate cr tx ty)
    (cairo:cairo-scale cr scale scale)
    (body)
    (cairo:cairo-restore cr)))

;;; ----------------------------------------------------------------- sprites
;;;
;;; A `sprite` is a cairo image surface loaded once from a PNG and blitted
;;; repeatedly.  Note: this cairo egg build has no
;;; cairo-paint-with-rectangle, so draw-sprite clips to the destination
;;; rect and paints the (possibly larger) source into it.

(define (make-sprite path)
  "Load a PNG file into an image surface.  Returns the surface."
  (cairo:cairo-image-surface-create-from-png path))

(define (sprite-width sprite)
  "Pixel width of a sprite surface."
  (cairo:cairo-image-surface-get-width sprite))

(define (sprite-height sprite)
  "Pixel height of a sprite surface."
  (cairo:cairo-image-surface-get-height sprite))

(define (draw-sprite cr sprite x y)
  "Blit `sprite` with its top-left corner at (x y), at native size."
  (draw-sprite-zoomed cr sprite x y 1.0))

(define (draw-sprite-zoomed cr sprite x y zoom)
  "Blit `sprite` with its top-left corner at (x y), scaled by `zoom` on both
     axes (native is 1.0).  Clipped to the destination rectangle so a zoomed
     sprite that runs off the canvas is not drawn outside."
  (let* ((sw (cairo:cairo-image-surface-get-width sprite))
         (sh (cairo:cairo-image-surface-get-height sprite))
         (dw (* sw zoom))
         (dh (* sh zoom)))
    (cairo:cairo-save cr)
    (begin
      (cairo:cairo-rectangle cr x y dw dh)
      (cairo:cairo-clip cr)
      (cairo:cairo-translate cr x y)
      (cairo:cairo-scale cr zoom zoom)
      (cairo:cairo-set-source-surface cr sprite 0.0 0.0)
      (cairo:cairo-paint cr)
      (cairo:cairo-restore cr))))

(define (sprite-destroy sprite)
  "Free a sprite surface (returns #f)."
  (when sprite (cairo:cairo-surface-destroy sprite))
  #f)
)
