;;; chui-allegro: Reusable graphical user interface on Allegro 5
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

(module chui-allegro *

(import scheme
	chicken.base
	chicken.file
	chicken.string
	chicken.platform
	
	srfi-1
	srfi-18
	(prefix allegro al:)
	matchable
	typed-records

	chui
	)

(define *refresh* #f)
(define *time-to-exit* #f)

;; keep the display referenced: the allegro egg attaches a finalizer
;; (free-display!) to the pointer returned by make-display, so if the
;; GUI loop's closures never touch it, the GC can destroy the window
;; mid-run and the next draw segfaults on a NULL target bitmap.
(define *display* #f)

;; Print an error and quit the program
(define (error-quit x)
  (print x)
  (exit 1))

;; A record storing data required to draw a scene
(define-record scene width height font fgcolor bgcolor)

(define (setup-allegro)
  ;; Initialize the Allegro library
  (if (not (al:init))
      (error-quit "Could not initialize Allegro"))
  ;; Initialize the addons we need
  (al:init-this '(keyboard mouse image font ttf primitives))
  (al:new-display-flags-set!
   (al:combine-flags al:display-flag->int '(windowed resizable))))

(define (run-gui name toplev)
  (set! *topwidget* toplev)

  (setup-allegro)

  (define main-display (al:make-display 800 450))
  (if (not main-display)
      (error-quit "Unable to create display"))
  (set! *display* main-display)
  (al:display-window-title-set! main-display name)

  ;; Event queue: display, mouse, and keyboard sources
  (define event-queue (al:make-event-queue))
  (al:event-queue-register-source! event-queue (al:display-event-source main-display))
  (al:event-queue-register-source! event-queue (al:mouse-event-source))
  (al:event-queue-register-source! event-queue (al:keyboard-event-source))

  ;; Load a font: prefer the repo copy, fall back to the system DejaVu
  (define font-path
    (or (find file-exists?
	      (list "data/DejaVuSans.ttf"
		    "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"))
	(error-quit "Unable to find DejaVuSans.ttf")))
  (define font-size 16)
  (define gui-font (al:load-ttf font-path font-size 0))
  (if (not gui-font)
      (error-quit (conc "Unable to load font: " font-path)))

  (define gui-scene (make-scene 800 450 gui-font
				(al:make-color-name "black")
				(al:make-color-name "white")))

  ;; Setup stuff needed for chui
  (native-color-number-type 'int)
  (native-color-proc al:make-color-rgb)
  (setup-color-library)
  (draw-rectangle-proc (lambda (x y w h color lt)
			 (al:draw-rectangle x y (+ x w) (+ y h) color lt)))
  (draw-filled-rectangle-proc (lambda (x y w h color)
				(al:draw-rectangle/fill x y (+ x w) (+ y h)
					color)))
  (with-clip-proc
   (lambda (x y w h thunk)
     (let ((old-clip (al:clipping-rectangle))) ;; (x y w h)
       (dynamic-wind
	(lambda () (al:clipping-rectangle-set! (to-int x) (to-int y)
					      (to-int w) (to-int h)))
	thunk
	(lambda () (apply al:clipping-rectangle-set!
			  (map to-int old-clip)))))))
  (text-width-height-proc (lambda (text #!optional (font #f))
			    (let ((f (or font (scene-font gui-scene))))
			      (values (al:font-width f text)
				      (al:font-line-height f)))))
  (draw-string-proc (lambda (x y t color #!optional (font #f))
		      (al:font-draw-string (or font (scene-font gui-scene))
					   color
					   (to-int x)
					   (to-int y)
					   'left t)))
  ;; font support: cache native TTF fonts per (path size) so styled
  ;; widgets can use different fonts/sizes cheaply.  #f path means
  ;; "the backend default font".
  (define font-cache '())
  (font-resolve-proc
   (lambda (path size)
     (let* ((fpath (or path font-path))
	    (key (list fpath size)))
       (let ((hit (assoc key font-cache)))
	 (if hit
	     (cdr hit)
	     (let ((f (if (and (eq? path #f) (= size font-size))
			  gui-font
			  (al:load-ttf fpath size 0))))
	       (when f (set! font-cache (cons (cons key f) font-cache)))
	       (or f gui-font)))))))
  (default-font gui-font)
  (default-draw-proc draw-widget)
  ;; End setup stuff

  (define (refresh-gui) ;; completely refresh/redraw the gui
    (al:clear-to-color (scene-bgcolor gui-scene))
    (show (re-place toplev 0 0))
    (set! *refresh* #t))

  ;; This is the gui itself
  (let* ((click-start-x 0)
	 (click-start-y 0)
	 (button-down? #f)
	 (drag-threshold^2 (* 2 2))
	 (dragging? #f)
	 (updater (make-widget-updater toplev)))

    (define (handle-motion mx my)
      ;; like chui-sdl2: distinguish click (no movement) from drag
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

    (define (handle-key k)
      (when *current-text-receiver*
	(case k
	  ((escape enter) (end-text-editing)) ;; done editing
	  ((backspace)    (edit-title *current-text-receiver* 'backspace))
	  ((delete)       (edit-title *current-text-receiver* 'delete))
	  ((left)         (move-cursor-left *current-text-receiver*))
	  ((right)        (move-cursor-right *current-text-receiver*))
	  ((up)           (move-cursor-up *current-text-receiver*))
	  ((down)         (move-cursor-down *current-text-receiver*))
	  ((tab)          (move-to-next-textbox)))
	(when *current-text-receiver*
	  (redraw *current-text-receiver* 'active))
	#t))

    ;; Start our main event loop via call/cc so we can exit cleanly
    (call/cc
     (lambda (quit)
       (define event (al:make-event))
       (refresh-gui)
       (al:flip-display)
       (let main-loop ()
	 ;; Grab and handle events; redraw only when something changed
	 (let ((changed #f))
	   (when (al:event-queue-timed-wait! event-queue event 0.01)
	     (let ((e-type (al:event-type event)))
	       (case e-type
		 ((display-close) (quit 0))
		 ((display-expose display-resize display-switch-in)
		  (set! changed #t))
		 ((mouse-button-down)
		  (let ((m-event (al:event->mouse-event event)))
		    (set! click-start-x (al:mouse-event-x m-event))
		    (set! click-start-y (al:mouse-event-y m-event))
		    (set! button-down? #t)
		    (set! dragging? #f)
		    (let-values (((c o) (updater 'left 'none
						 (al:mouse-event-x m-event)
						 (al:mouse-event-y m-event))))
		      (set! changed c))))
		 ((mouse-axes)
		  ;; allegro reports motion as mouse-axes with dx/dy
		  (let ((m-event (al:event->mouse-event event)))
		    (when (or (not (zero? (al:mouse-event-dx m-event)))
			      (not (zero? (al:mouse-event-dy m-event))))
		      (let-values (((c o)
				    (handle-motion (al:mouse-event-x m-event)
						   (al:mouse-event-y m-event))))
			(set! changed c)))))
		 ((mouse-button-up)
		  (let ((m-event (al:event->mouse-event event)))
		    (set! button-down? #f)
		    (let-values (((c o)
				  (if dragging?
				      (begin
					(set! dragging? #f)
					(updater 'left 'drag
						 (al:mouse-event-x m-event)
						 (al:mouse-event-y m-event)))
				      (updater 'left 'click
					       (al:mouse-event-x m-event)
					       (al:mouse-event-y m-event)))))
		      (set! changed c))))
		 ((key-down)
		  (let ((k (al:keyboard-event-keycode
			    (al:event->keyboard-event event))))
		    (set! changed (handle-key k))))
		 ((key-char)
		  ;; printable text input
		  (when *current-text-receiver*
		    (let ((u (al:keyboard-event-unichar
			      (al:event->keyboard-event event))))
		      (when (and u (> u 31))
			(insert-char-at-cursor *current-text-receiver*
					       (string (integer->char u)))
			(redraw *current-text-receiver* 'active)
			(set! changed #t)))))
		 (else #f))))
	   (when (or changed *refresh*)
	     (refresh-gui)
	     (al:flip-display)))
	 (thread-sleep! 0.01)
	 (unless *time-to-exit*
	   (main-loop)))))))

)
