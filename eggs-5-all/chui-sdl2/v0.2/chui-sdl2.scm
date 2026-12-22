;;; chui-sdl2: Reusable graphical user interface for SDL2 in Chicken Scheme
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

(module chui-sdl2 *

(import scheme
	chicken.base
	chicken.blob
	chicken.file
	chicken.string
	chicken.platform
	chicken.foreign
	
	srfi-4
	srfi-18
	(prefix sdl2 sdl2:) 
	(prefix sdl2-ttf ttf:)
        (prefix sdl2-image img:)
        (prefix cairo cairo:)
        matchable
	typed-records

	chui
	)

(foreign-declare "#include <cairo/cairo.h>")

(define cairo-image-surface-get-data
  (foreign-lambda c-pointer "cairo_image_surface_get_data" c-pointer))

(define cairo-image-surface-get-stride
  (foreign-lambda int "cairo_image_surface_get_stride" c-pointer))

;; SDL_RWFromMem without pulling in SDL headers (the sdl2 egg already
;; links libSDL2; we only need the symbol).  The u8vector foreign type
;; passes the array pointer; strings cannot be passed directly because
;; the PNG bytes contain NULs.
(foreign-declare "extern void *SDL_RWFromMem(void *mem, int size);")
(define sdl-rw-from-mem
  (foreign-lambda c-pointer "SDL_RWFromMem" u8vector int))

;; decode the PNG embedded in the chui egg into a surface
(define (atlas-strip-from-bytes b)
  (let ((v (blob->u8vector (string->blob b))))
    (img:load-rw* (sdl-rw-from-mem v (u8vector-length v)) #f)))

;; (trace-call-sites #t)

;; Set params
;;

(define (draw-string-to-window window renderer font text x y color)
  (when (> (string-length text) 0)   ;; SDL_ttf errors on zero-width text
    (let* ((surface (ttf:render-text-blended* font text color))
           (texture (and surface (sdl2:create-texture-from-surface* renderer surface)))
           (tw (if surface (sdl2:surface-w surface) 0))
           (th (if surface (sdl2:surface-h surface) 0)))
      (when (and texture (> tw 0) (> th 0))
        (let* ((rect (sdl2:make-rect x y tw th)))
          (sdl2:render-copy! renderer texture #f rect)))
      (when texture (sdl2:destroy-texture! texture))
      (when surface (sdl2:free-surface! surface)))))

;; NOTE: for sdl2 only one window frame can be created

(define *refresh* #f)
(define *time-to-exit* #f)

(define window-options (make-parameter '((x . 800)
					 (y . 450)
					 (renderer-opts software) ;; => '(software)
					 (cooperative-threads . #f)
					 )))
(define (get-opt key #!optional (default #f))
  (or (alist-ref key (window-options))
      default))
(define (set-opt! key val)
  (window-options (alist-update key val (window-options))))

;;   
(define (run-gui name toplev)
  (set! *topwidget* toplev)

  (when (get-opt 'cooperative-threads)
    (cooperative-threads! #t))

  ;; create a window to work with
  (when (not (sdl2:init! '(video)))
    (print "Failed to init SDL2")
    (exit 1))
  (when (not (ttf:init!))
    (print "Failed to init sdl2-ttf")
    (sdl2:quit!))
  (when (null? (img:init! '(png jpg)))
    (print "Failed to init sdl2-image")
    (sdl2:quit!))
  (define window (sdl2:create-window! name 'undefined 'undefined (get-opt 'x)(get-opt 'y)))
  (when (not window)
    (print "Failed to create window")
    (sdl2:quit!))
  (define renderer (sdl2:create-renderer! window -1 (get-opt 'renderer-opts)))
  (when (not renderer)
    (print "Failed to create renderer")
    (sdl2:destroy-window! window)
    (sdl2:quit!))
  
  (define (run-loop-quit)
    (when (get-opt 'cooperative-threads)
      (cooperative-threads! #f))
    (sdl2:destroy-renderer! renderer)
    (sdl2:destroy-window! window)
    (sdl2:quit!)
    (exit 0))

  (define (refresh-gui #!optional (force-layout? #f)) ;; completely refresh/redraw the gui
    (when (or force-layout? (layout-dirty? toplev))
      (re-place toplev 0 0)
      (clear-layout-dirty! toplev))
    ;; clear background
    (sdl2:render-draw-color-set! renderer (sdl2:make-color 128 128 128 255))
    (sdl2:render-clear! renderer)
    (show toplev)
    (set! *refresh* #f))
  
  ;; This is the gui itself
  (let* ((lastclick #f)
	 (click-start-x 0)
	 (click-start-y 0)
	 (last-mouse-x 0)   ;; SDL wheel events carry no cursor
	 (last-mouse-y 0)   ;; position; track it from motion/button
	 (button-down? #f)
	 (drag-threshold^2 (* 2 2)) ;; drag threshold is 5 pixels
	 (dragging? #f)
	 (single-click? #f)
	 (updater (make-widget-updater toplev))
	 ;; (refresh #t)
	 (install-home (conc (installation-repository)
			     "/../../../share/chicken"))
	 (font-size 16)
	 (ubuntu-font (and (file-exists? "/usr/share/fonts/truetype/ubuntu/UbuntuSans[wdth,wght].ttf")
			   (ttf:open-font "/usr/share/fonts/truetype/ubuntu/UbuntuSans[wdth,wght].ttf" font-size)))
	 (nerd-font (and (file-exists? "/home/matt/.local/share/fonts/0xProtoNerdFont-Regular.ttf")
			 (ttf:open-font "/home/matt/.local/share/fonts/0xProtoNerdFont-Regular.ttf" font-size)))
	 (gui-font (or nerd-font ubuntu-font))) ;; nerd font preferred, Ubuntu fallback
    ;; Setup parameters needed for chui
    ;;
    ;; font support: cache native TTF fonts per (path size) so styled
    ;; widgets can use different fonts/sizes cheaply.  #f path means
    ;; "the backend default font".
    (define default-font-path
      (if (file-exists? "/home/matt/.local/share/fonts/0xProtoNerdFont-Regular.ttf")
	  "/home/matt/.local/share/fonts/0xProtoNerdFont-Regular.ttf"
	  "/usr/share/fonts/truetype/ubuntu/UbuntuSans[wdth,wght].ttf"))
    (define font-cache '())
    ;; tree atlas state: the loaded strip surface + per-tile textures
    (define atlas-strip-surface #f)
    (define atlas-tile-cache '())      ;; ((index . (tex w . h)) ...)
    (define atlas-num-tiles 10)        ;; keep in sync with tools/gen-tree-atlas.scm
    (font-resolve-proc
     (lambda (path size)
       (let* ((font-path (or path default-font-path))
	      (key (list font-path size)))
	 (let ((hit (assoc key font-cache)))
	   (if hit
	       (cdr hit)
	       (let ((f (if (and (eq? path #f) (= size font-size))
			    gui-font
			    (ttf:open-font font-path size))))
		 (when f (set! font-cache (cons (cons key f) font-cache)))
		 (or f gui-font)))))))
    (default-font gui-font)
    (image-load-proc (lambda (obj image-path)
		       (let ((surface (img:load* image-path)))
			 (if (not surface)
			     (begin
			       (print "ERROR: failed to load "image-path)
			       (values 0 0))
			     (let* ((texture (sdl2:create-texture-from-surface* renderer surface))
				    (w (sdl2:surface-w surface))
				    (h (sdl2:surface-h surface)))
			       (guiobj-content-set! obj texture)
			       (sdl2:free-surface! surface)
			       (values w h))))))
    ;; tree atlas: load the strip once, crop each tile into its own
    ;; texture (cached per tile index).  render-copy-ex! with a src
    ;; rect would avoid the crop, but a per-tile texture keeps the
    ;; draw path identical to other images.
    (atlas-tile-proc
     (lambda (obj tile-index)
       (let ((hit (assoc tile-index atlas-tile-cache)))
	 (if hit
	     (let* ((rec (cdr hit)))
	       (guiobj-content-set! obj (car rec))
	       (values (car (cdr rec)) (cdr (cdr rec))))
	     (let ((strip (or atlas-strip-surface
			      (let ((s (or (and (file-exists? (tree-atlas-path))
					       (img:load* (tree-atlas-path)))
					  ;; no file where the path says: use
					  ;; the PNG embedded in the chui egg
					  (let ((b (tree-atlas-bytes)))
				   	    (and b (atlas-strip-from-bytes b))))))
				(when s (set! atlas-strip-surface s))
				s))))
	       (if (not strip)
		   (begin
		     (print "ERROR: failed to load tree atlas " (tree-atlas-path))
		     (values 0 0))
		   (let* ((tw (inexact->exact (round (/ (sdl2:surface-w strip)
						       atlas-num-tiles))))
			  (th (sdl2:surface-h strip))
			  (sub (sdl2:create-rgb-surface* 32 tw th 32
							#x00FF0000 #x0000FF00 #x000000FF #xFF000000)))
		     (if (not sub)
			 (values 0 0)
			 (begin
			   (sdl2:blit-surface! strip
					       (sdl2:make-rect (* tile-index tw) 0 tw th)
					       sub (sdl2:make-rect 0 0 tw th))
			   (let ((tex (sdl2:create-texture-from-surface* renderer sub)))
			     (sdl2:free-surface! sub)
			     (if (not tex)
				 (values 0 0)
				 (begin
				   (set! atlas-tile-cache
					 (cons (cons tile-index (cons tex (cons tw th)))
					       atlas-tile-cache))
				   (guiobj-content-set! obj tex)
				   (values tw th)))))))))))))
    (draw-rectangle-proc (lambda (x y w h color lt)
			   (sdl2:render-draw-color-set! renderer color)
			   (sdl2:render-draw-rect! renderer (sdl2:make-rect x y w h))))
    (draw-filled-rectangle-proc (lambda (x y w h color)
				  (sdl2:render-draw-color-set! renderer color)
				  (sdl2:render-fill-rect! renderer (sdl2:make-rect x y w h))))
    ;; (define font-size (measure-text-ex font-ttf msg (font-base-size font-ttf) 1.0))
    (text-width-height-proc (lambda (text #!optional (font #f))
			      ;; (size-text font text)
			      (if (zero? (string-length text))
				  (values 0 0)
				  (ttf:size-text (or font gui-font) text))))
    (draw-string-proc (lambda (x y t color #!optional (font #f))
			(draw-string-to-window window renderer (or font gui-font) t x y color)))
    (draw-image-proc (lambda (texture x y w h)
		       (let ((rect (sdl2:make-rect x y w h)))
			 (sdl2:render-copy! renderer texture #f rect))))
    (with-clip-proc
     (lambda (x y w h thunk)
       (let ((was-enabled (sdl2:render-clip-enabled? renderer))
	     (old-clip    (sdl2:render-clip-rect renderer)))
	 (dynamic-wind
	  (lambda ()
	    (sdl2:render-clip-rect-set! renderer
				       (sdl2:make-rect (to-int x) (to-int y)
						       (max 0 (to-int w))
						       (max 0 (to-int h)))))
	  thunk
	  (lambda ()
	    (if was-enabled
		(sdl2:render-clip-rect-set! renderer old-clip)
		(sdl2:render-clip-rect-set! renderer #f)))))))
    (draw-canvas-proc
     (lambda (obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
       (let ((draw-fn (guiobj-content obj)))
         (when (and draw-fn (procedure? draw-fn) (> w 0) (> h 0))
           (let* ((iw (to-int w))
                  (ih (to-int h))
                  ;; 0 = CAIRO_FORMAT_ARGB32
                  (csurf (cairo:cairo-image-surface-create 0 iw ih))
                  (cr (if csurf (cairo:cairo-create csurf) #f)))
             (when (and csurf cr)
               (dynamic-wind
                 (lambda () #f)
                 (lambda ()
                   ;; Invoke user Cairo drawing procedure
                   (draw-fn cr iw ih)
                   (cairo:cairo-surface-flush csurf)
                   ;; Convert Cairo pixel data to SDL2 surface & texture
                   (let* ((data (cairo-image-surface-get-data csurf))
                          (stride (cairo-image-surface-get-stride csurf))
                          (ssurf (if data
                                     (sdl2:create-rgb-surface-from*
                                      data iw ih 32 stride
                                      #x00FF0000 #x0000FF00 #x000000FF #xFF000000)
                                     #f))
                          (tex (if ssurf (sdl2:create-texture-from-surface* renderer ssurf) #f)))
                     (when (and ssurf tex (> iw 0) (> ih 0))
                       (sdl2:render-copy! renderer tex #f (sdl2:make-rect (to-int x) (to-int y) iw ih)))
                     (when tex (sdl2:destroy-texture! tex))
                     (when ssurf (sdl2:free-surface! ssurf))))
                 (lambda ()
                   (when cr (cairo:cairo-destroy cr))
                   (when csurf (cairo:cairo-surface-destroy csurf))))))))))
    (default-draw-proc draw-widget)
    ;; End setup stuff
	 
    (native-color-number-type 'int)
    (native-color-proc (lambda (r g b)(sdl2:make-color r g b 255)))

    (setup-color-library) ;; do once after native-color-proc is defined 

    ;;======================================================================
    ;; put handlers here
    ;;======================================================================

    ;; takes an even and dispatches needed actions. returns #t if gui was changed
    ;; #f otherwise.
    ;;
    (define (handle-events event)
      
      ;; do we have a mouse click (down -> up and no movement) or
      ;; a drag (down -> move -> up)
      
	(case (sdl2:event-type event)
	  
	  ;; 1. Button down: record start position
	  ((mouse-button-down)
	   (let ((mx (sdl2:mouse-button-event-x event))
	  (my (sdl2:mouse-button-event-y event)))
	     (set! click-start-x mx)
	     (set! click-start-y my)
	     (set! last-mouse-x mx)
	     (set! last-mouse-y my)
	     (set! dragging? #f)
	     (set! button-down? #t)
	     (set! single-click? #f)
	     (updater 'left 'none mx my) ;; updater returns values changed, obj, changed is first
	     ))

	  ;; 2. Motion: check if we've exceeded the movement threshold
	  ((mouse-motion)
	   (let ((mx (sdl2:mouse-motion-event-x event))
	  (my (sdl2:mouse-motion-event-y event)))
	     (set! last-mouse-x mx)
	     (set! last-mouse-y my)
	     (if (and button-down? dragging?)
		 (updater 'left 'drag mx my)
		 (let ((dx (- mx click-start-x))
		       (dy (- my click-start-y)))
		   (if (and button-down?
			    (> (+ (* dx dx)(* dy dy)) drag-threshold^2))
		       (begin
			 (set! dragging? #t)
			 (updater 'left 'drag mx my))
		       (updater 'none 'move mx my))))))
	   
	  ;; 3. Button up: decide based on dragging state
	  ((mouse-button-up)
	   (let ((mx (sdl2:mouse-button-event-x event))
	  (my (sdl2:mouse-button-event-y event)))
	     (set! last-mouse-x mx)
	     (set! last-mouse-y my)
	     (set! button-down? #f)
	     (if dragging?
	  (begin
	  (set! dragging? #f)
	  (updater 'left 'drag mx my))
	  (begin
	  (set! single-click? #t)
	  (set! dragging? #f)
	  (updater 'left 'click mx my)))))

	  ;; 3b. Wheel: mouse-wheel-event-x/y are the wheel DELTAS (SDL
	  ;;     wheelX/wheelY), NOT a position -- use the tracked cursor
	  ;;     position so the updater hit-tests the widget under the mouse.
	  ((mouse-wheel)
	   (updater 'none 'wheel last-mouse-x last-mouse-y
	  (sdl2:mouse-wheel-event-y event)))
	  	  ;; 4. Window exposed/shown: the X server (especially under VNC, after
	  	  ;;    mapping/occlusion or reconnect) is requesting a fresh frame; the
	  	  ;;    previously presented one may have been lost, so force a full
	  	  ;;    redraw (canvas texture blits included) and return a change.
	  ((window-event)
	   (let ((we (sdl2:window-event-event event)))
	     (if (or (eq? we 'exposed)
	             (eq? we 'shown)
	             (eq? we 'maximized)
	             (eq? we 'resized)
	             (eq? we 'size-changed))
	         (begin
	           (request-layout! toplev)
	           #t)
	         #f)))
	  ((text-input)
	   (if *current-text-receiver*
	       (let* ((text-in (sdl2:text-input-event-text event)))
		 (insert-char-at-cursor *current-text-receiver* text-in)
		 (redraw *current-text-receiver* 'active)
		 #t)
	       #f)) ;; yes, it was changed
	  ((key-down)
           (if *current-text-receiver*
               (begin
                 (let ((key (sdl2:keysym-sym (sdl2:keyboard-event-keysym event))))
	           (case key
                     ((escape return) (end-text-editing)) ;; done editing
                     ((backspace)     (edit-title *current-text-receiver* 'backspace))
		     ((delete)        (edit-title *current-text-receiver* 'delete))
		     ((left)          (move-cursor-left *current-text-receiver* ))
		     ((right)         (move-cursor-right *current-text-receiver*))
		     ((up)            (move-cursor-up *current-text-receiver*))
		     ((down)          (move-cursor-down *current-text-receiver*))
		     ((tab)	      (move-to-next-textbox))))
	         (when *current-text-receiver*
	           (redraw *current-text-receiver* 'active))
	         #t)
               #f))
	  (else #f)))
	
    (request-layout! toplev)
    (refresh-gui)
    (sdl2:render-present! renderer)
    (let loop ()
      ;; bound the event wait by the earliest pending timer so
      ;; timers fire without user input (ms; #f = wait forever)
      (let* ((delay-sec (next-timer-delay))
	     (first-event (if delay-sec
			      (sdl2:wait-event-timeout!
			       (inexact->exact (round (min 1000 (* delay-sec 1000)))))
			      (sdl2:wait-event!))))
        ;; Drain initial event plus all queued events; coalesce repaints
        (let drain ((event first-event)
                    (changed #f))
          (if (and event (not *time-to-exit*))
              (begin
                (when (sdl2:quit-event? event)
                  (run-loop-quit))
                (let ((c (handle-events event)))
                  (if single-click? (set! single-click? #f))
                  (drain (sdl2:poll-event!) (or changed c))))
              (unless *time-to-exit*
                (if single-click? (set! single-click? #f))
                ;; timers: fire due procs on the GUI thread; a fired proc
                ;; returning #t requests a full refresh
                (when (poll-timers!) (set! changed #t))
                (when (or changed *refresh*)
                  (refresh-gui)
                  (sdl2:render-present! renderer)))))
        (unless *time-to-exit*
	  (loop))))
    (when (get-opt 'cooperative-threads)
      (cooperative-threads! #f))
    ;(if font (ttf:close-font! font))
    (sdl2:destroy-renderer! renderer)
    (sdl2:destroy-window! window)
    (sdl2:quit!)))
)
