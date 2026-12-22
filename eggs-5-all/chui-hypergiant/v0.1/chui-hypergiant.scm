;;; chui-hypergiant: Reusable graphical user interface on Hypergiant (OpenGL)
;;;
;; Copyright (C) 2025-2026 Matt Welland
;;
;; Redistribution and use in source and binary forms, with or without
;; modification, is permitted.
;;
;; THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS
;; OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
;; WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
;; ARE DISCLAIMED.  IN NO EVENT SHALL THE AUTHOR OR CONTRIBUTORS BE
;; LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
;; CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT
;; OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR
;; BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
;; LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
;; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE
;; USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH
;; DAMAGE.
;;
;;======================================================================

(module chui-hypergiant *

(import scheme
	chicken.base
	chicken.file
	chicken.string
	chicken.platform

	srfi-1
	srfi-18
	srfi-69
	(prefix hypergiant hpg:)
	(prefix glfw3 glfw:)
	matchable
	typed-records

	chui
	)

(define *refresh* #f)
(define *time-to-exit* #f)

;; retained-mode bookkeeping: each widget maps to the list of scene
;; nodes its last draw produced; redrawing a widget deletes those
;; nodes and creates new ones.
(define *widget-nodes* (make-hash-table eq?))
(define *drawing-obj* #f)   ;; set by the default-draw-proc wrapper
(define *face* #f)          ;; loaded font face
(define *font-size* 16)

;; depth ramp: hypergiant enables GL_DEPTH_TEST (LESS) and same-z
;; coplanar fragments fail it, so each successive draw gets a slightly
;; larger z (closer to the ui camera at z=1; the near plane sits at
;; world z=0, so usable z is negative). hyperscene sorts renderables
;; back-to-front, so z order == creation order == correct occlusion.
;; Reset on full refresh.
(define *z-index* 0)
(define (next-z)
  (set! *z-index* (+ *z-index* 1))
  (min -0.001 (+ -0.5 (* *z-index* 0.00001))))

;; mesh cache: rectangle meshes keyed by (w h r g b) so repeated draws
;; of same-size widgets reuse GPU buffers.
(define *rect-mesh-cache* (make-hash-table equal?))

(define (error-quit x)
  (print x)
  (exit 1))

;; chui world mapping: the hypergiant ui ortho camera puts world point
;; (x, -y) at screen pixel (x, y) with y increasing downward.
(define (->world x y z) (hpg:make-point x (- y) z))

(define (rect-mesh w h rgb)
  (let* ((key (list w h (car rgb) (cadr rgb) (caddr rgb)))
	 (cached (hash-table-ref/default *rect-mesh-cache* key #f)))
    (if cached
	cached
	(let ((m (hpg:rectangle-mesh w h centered?: #f
				     color: (lambda (_) rgb))))
	  (hash-table-set! *rect-mesh-cache* key m)
	  m))))

(define (register-node! node)
  (when *drawing-obj*
    (hash-table-update!/default *widget-nodes* *drawing-obj*
				  (lambda (n) (cons node n)) '())))

(define (add-filled-rect x y w h rgb)
  (when (> w 0)
    (register-node!
     (hpg:add-node hpg:ui hpg:color-pipeline-render-pipeline
		   mesh: (rect-mesh w h rgb)
		   position: (->world x (+ y h) (next-z))))))

;; chui's outline request: draw the border as four thin filled rects
;; (rectangle-mesh bakes triangle indices, so line modes don't work
;; with it).
(define (add-outline x y w h rgb lt)
  (let ((t (max 1 (inexact->exact (round lt)))))
    (add-filled-rect x       y       w       t rgb)
    (add-filled-rect x       (+ y (- h t)) w t rgb)
    (add-filled-rect x       y       t       h rgb)
    (add-filled-rect (+ x (- w t)) y  t       h rgb)))

(define (add-text x y text rgb #!optional (font #f))
  (let ((f (or font *face*)))
    (unless (or (zero? (string-length text)) (not f))
      (register-node!
       (hpg:add-node hpg:ui hpg:text-pipeline-render-pipeline
		     ;; y offset approximates the ascender so the glyph
		     ;; top lands at the chui-requested y
		     mesh: (hpg:string-mesh text f
					    y: (inexact->exact
						(round (* 0.8 (hpg:face-height f)))))
		     color: (apply hpg:make-rgb-color rgb)
		     tex: (hpg:face-atlas f)
		     position: (->world x y (next-z)))))))

;; delete the scene nodes a widget's previous draw created
(define (clear-widget-nodes! obj)
  (for-each hpg:delete-node (hash-table-ref/default *widget-nodes* obj '()))
  (hash-table-delete! *widget-nodes* obj))

(define (clear-all-nodes!)
  (hash-table-for-each
   *widget-nodes*
   (lambda (obj nodes) (for-each hpg:delete-node nodes)))
  (hash-table-clear! *widget-nodes*))

(define (refresh-gui toplev)
  (clear-all-nodes!)
  (set! *z-index* 0)
  (show (re-place toplev 0 0)))

(define (run-gui name toplev)
  (set! *topwidget* toplev)

  ;; font: prefer repo copy, fall back to system DejaVu
  (define font-path
    (or (find file-exists?
	      (list "data/DejaVuSans.ttf"
		    "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"))
	(error-quit "Unable to find DejaVuSans.ttf")))

  ;; Setup stuff needed for chui. Colors stay as float RGB lists;
  ;; converted per pipeline at draw time.
  (native-color-number-type 'float)
  (native-color-proc (lambda (r g b) (list r g b)))
  (setup-color-library)

  (draw-rectangle-proc
   (lambda (x y w h color lt) (add-outline x y w h color lt)))
  (draw-filled-rectangle-proc
   (lambda (x y w h color) (add-filled-rect x y w h color)))
  (text-width-height-proc
   (lambda (text #!optional (font #f))
     (let ((f (or font *face*)))
       (values (inexact->exact (round (hpg:string-width text f)))
	      (hpg:face-height f)))))
  (draw-string-proc
   (lambda (x y t color #!optional (font #f)) (add-text x y t color font)))

  (define font-cache '())
  (font-resolve-proc
   (lambda (path size)
     (let* ((fpath (or path font-path))
	    (key (list fpath size)))
       (let ((hit (assoc key font-cache)))
	 (if hit
	     (cdr hit)
	     (let ((face (hpg:load-face fpath (or size *font-size*))))
	       (when face (set! font-cache (cons (cons key face) font-cache)))
	       (or face *face*)))))))

  ;; wrap draw-widget so the rect/string procs know which widget is
  ;; being drawn (chui core doesn't pass obj to them), and so each
  ;; widget draw replaces its previous scene nodes
  (default-draw-proc
   (lambda (obj state)
     (set! *drawing-obj* obj)
     (clear-widget-nodes! obj)
     (draw-widget obj state)
     (set! *drawing-obj* #f)))

  ;; mouse state
  (let ((button-down? #f)
	(dragging? #f)
	(click-start-x 0)
	(click-start-y 0)
	(drag-threshold^2 (* 2 2))
	(updater #f))

    (define (handle-motion mx my)
      (if (and button-down? dragging?)
	  (updater 'left 'drag mx my)
	  (let ((dx (- mx click-start-x))
		(dy (- my click-start-y)))
	    (if (and button-down?
		     (> (+ (* dx dx) (* dy dy)) drag-threshold^2))
		(begin
		  (set! dragging? #t)
		  (updater 'left 'drag mx my))
		(updater 'none 'move mx my)))))

    (define (handle-key-press key)
      (when *current-text-receiver*
	(case key
	  ((escape enter) (set! *current-text-receiver* #f)) ;; done editing
	  ((backspace)    (edit-title *current-text-receiver* 'backspace))
	  ((delete)       (edit-title *current-text-receiver* 'delete))
	  ((left)         (move-cursor-left *current-text-receiver*))
	  ((right)        (move-cursor-right *current-text-receiver*))
	  ((tab)          (move-to-next-textbox)))
	(when *current-text-receiver*
	  (redraw *current-text-receiver* 'active))
	(set! *refresh* #t)))

    (define (init-scene)
      ;; match the chui-sdl2 gray background (hypergiant defaults to black)
      (hpg:gl:clear-color 0.5 0.5 0.5 1.0)
      (set! *face* (hpg:load-face font-path *font-size*))
      (if (not *face*)
	  (error-quit (conc "Unable to load font: " font-path)))
      (set! updater (make-widget-updater toplev))

      ;; input wiring
      (hpg:cursor-movement-callback
       (lambda (x y)
	 (let-values (((changed obj) (handle-motion x y)))
	   (when changed (set! *refresh* #t)))))
      (hpg:push-mouse-bindings
       (hpg:make-bindings
	(list
	 (list 'left glfw:+mouse-button-left+
	       press:
	       (lambda ()
		 (let-values (((x y) (hpg:get-cursor-position)))
		   (set! button-down? #t)
		   (set! dragging? #f)
		   (set! click-start-x x)
		   (set! click-start-y y)
		   (let-values (((c o) (updater 'left 'none x y)))
		     (when c (set! *refresh* #t)))))
	       release:
	       (lambda ()
		 (let-values (((x y) (hpg:get-cursor-position)))
		   (set! button-down? #f)
		   (let-values (((c o)
				 (if dragging?
				     (begin (set! dragging? #f)
					    (updater 'left 'drag x y))
				     (updater 'left 'click x y))))
		     (when c (set! *refresh* #t)))))))))
      (hpg:push-key-bindings
       (hpg:make-bindings
	(list
	 (list 'backspace glfw:+key-backspace+
	       press: (lambda () (handle-key-press 'backspace)))
	 (list 'delete glfw:+key-delete+
	       press: (lambda () (handle-key-press 'delete)))
	 (list 'left glfw:+key-left+
	       press: (lambda () (handle-key-press 'left)))
	 (list 'right glfw:+key-right+
	       press: (lambda () (handle-key-press 'right)))
	 (list 'tab glfw:+key-tab+
	       press: (lambda () (handle-key-press 'tab)))
	 (list 'escape glfw:+key-escape+
	       press: (lambda () (handle-key-press 'escape)))
	 (list 'enter glfw:+key-enter+
	       press: (lambda () (handle-key-press 'enter))))))
      (hpg:char-callback
       (lambda (codepoint)
	 (when (and *current-text-receiver* (> codepoint 31))
	   (insert-char-at-cursor *current-text-receiver*
				  (string (integer->char codepoint)))
	   (redraw *current-text-receiver* 'active)
	   (set! *refresh* #t))))

      (refresh-gui toplev))

    (define (update delta)
      (when *refresh*
	(set! *refresh* #f)
	(refresh-gui toplev)))

    (hpg:start 800 450 name
      init: init-scene
      update: update
      cleanup: (lambda () (clear-all-nodes!)))
    ))

)
