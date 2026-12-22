;;; chui: Reusable graphical user interface for Chicken Scheme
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

(module chui-raylib *

(import scheme
	chicken.base
	chicken.file
	chicken.string
	chicken.platform

	srfi-18
	raylib
	matchable
	typed-records

	chui
	)

;; Set params
;;

;; NOTE: for raylib only one window frame can be created

(define *refresh* #f)
;;   
(define (run-gui name toplev)
  (set! *topwidget* toplev)

  ;; create a window to work with
  (set-config-flags FLAG_WINDOW_HIGHDPI)
  (set-config-flags FLAG_WINDOW_RESIZABLE)
  (init-window 800 450 name)
  
  ;; This is the gui itself
  (let* ((lastclick #f)
	 (updater (make-widget-updater toplev))
	 ;; (refresh #t)
	 (install-home (conc (installation-repository)
			     "/../../../share/chicken"))
	 (gui-font (load-font (conc install-home"/pixantiqua.ttf")))
	 (font-size 16))
    (set! *refresh* #t)
    ;; Setup stuff needed for chui
    (native-color-number-type 'int)
    (native-color-proc (lambda (r g b)(make-color r g b 255)))
    (setup-color-library)
    (image-load-proc (lambda (obj image-path)
		       (if (not (file-exists? image-path))
			   (begin
			     (print "ERROR: failed to load " image-path)
			     (values 0 0))
			   (let* ((texture (load-texture image-path))
				  (w (texture-width texture))
				  (h (texture-height texture)))
			     (guiobj-content-set! obj texture)
			     (values w h)))))
    (draw-image-proc (lambda (texture x y w h)
		       (let ((source-rec (make-rect 0 0 (texture-width texture) (texture-height texture)))
			     (dest-rec (make-rect x y w h)))
			 (draw-texture-pro texture source-rec dest-rec (make-vec2 0 0) 0.0 WHITE))))
    (draw-rectangle-proc (lambda (x y w h color lt)
			   (draw-rectangle-lines x y w h color)))
    (draw-filled-rectangle-proc draw-rectangle)
    ;; (define font-size (measure-text-ex font-ttf msg (font-base-size font-ttf) 1.0))
    ;; raylib bakes glyphs at load size: a styled "native font" here is
    ;; an opaque vector #(font baked-size); the procs below unpack it.
    (text-width-height-proc (lambda (text #!optional (font #f))
			      (let-values (((f size)
					    (if font
						(values (vector-ref font 0) (vector-ref font 1))
						(values gui-font font-size))))
				(let* ((res (measure-text-ex f text size 1.0)))
				  ;; (print text", res="res)
				  (values (to-int (vec2-x res))
					  (to-int (vec2-y res)))))))

    (draw-string-proc (lambda (x y t color #!optional (font #f))
			(let-values (((f size)
				      (if font
					  (values (vector-ref font 0) (vector-ref font 1))
					  (values gui-font font-size))))
			  (draw-text-ex f t (make-vec2 (to-int x)
						      (to-int y))
					size 1.0 color))))
    ;; font support: cache native fonts per (path size).  #f path =
    ;; backend default; load-font-ex bakes TTF glyphs at the size.
    (define default-font-path (conc install-home "/pixantiqua.ttf"))
    (define font-cache (list (cons (list #f font-size)
				   (vector gui-font font-size))))
    (font-resolve-proc
     (lambda (path size)
       (let ((key (list path size)))
	 (let ((hit (assoc key font-cache)))
	   (if hit
	       (cdr hit)
	       (let ((f (if (or (eq? path #f) (file-exists? path))
			    (load-font-ex (or path default-font-path) size 0)
			    #f)))
		 (if (or (not f) (null? f))
		     (car font-cache)
		     (let ((rec (vector f size)))
		       (set! font-cache (cons (cons key rec) font-cache))
		       rec))))))))
    (default-font (vector gui-font font-size))
    (with-clip-proc
     (lambda (x y w h thunk)
       (with-scissor-mode (to-int x) (to-int y) (to-int w) (to-int h) thunk)))
    (default-draw-proc draw-widget)
    ;; NOTE: canvas widgets fall back to chui's placeholder draw-canvas;
    ;; a Cairo->raylib texture bridge needs LoadTextureFromImage bindings
    ;; in the raylib egg (not present in raylib 1.2.0).
    ;; End setup stuff
    
    ;;(ezx-redraw ezx)
    (let loop () ;; Get mouse input and loop
      (with-drawing
       (lambda ()
	 ;; (let-values ([(b x y) (ezx-sensebutton ezx)])
	 (if *refresh*
	     (begin
	       (clear-background RAYWHITE)
	       (show (re-place toplev 0 0))
	       (set! *refresh* #f))
	     (thread-sleep! 0.1))
	 (let* ((x (get-mouse-x))
		(y (get-mouse-y))
		(mb (cond
		      ((mouse-button-pressed? 0) 'left)
		      ((mouse-button-pressed? 1) 'right)
		      ((mouse-button-pressed? 2) 'middle)
		      (else 'none)))
		(mb-mode (if (and (eq? mb 'left)
				  (mouse-button-down? 0))
			     'drag
			     'none)))
	   (unless (eq? mb lastclick)
	     (set! lastclick mb)
	     (set! *refresh* #t))
	   (when *current-text-receiver*
	     ;; Get writable characters
	     (let keys-loop ()
	       (let* ((key (get-char-pressed)))
		 (when (not (eq? key 0))
		   (insert-char-at-cursor
		    *current-text-receiver*
		    key)
		   ;; Where best to put this?
		   (redraw *current-text-receiver* 'active)
		   (set! *refresh* #t)
		   (keys-loop))))
	     (let keys-loop2 ((count 0))
	       (let* ((key (get-key-pressed)))
		 (if (eq? key 0)
		     (loop)
		     (begin
		       (case key
			 ((263)(move-cursor-left *current-text-receiver*))
			 ((262)(move-cursor-right *current-text-receiver*))
			 ((265)(move-cursor-up *current-text-receiver*))
			 ((264)(move-cursor-down *current-text-receiver*))
			 ((259)(edit-title *current-text-receiver* 'backspace))
			 ((261)(edit-title *current-text-receiver* 'delete))
			 ((258) ;; Tab
			  (move-to-next-textbox)
			  (when *current-text-receiver*
			    (redraw *current-text-receiver* 'active)))
			 ((256 257) ;; Esc / Enter
			  (end-text-editing))
 			 (else 
 			  (redraw *current-text-receiver* 'active)
 			  (loop)))
		       (thread-sleep! 0.01)
		       (if (< count 5)
			   (keys-loop2 (+ count 1)))))))
	     (loop))
	     ;; hover repaint: the updater reports whether it changed any widget
	     ;; state (hover in/out, click); without this the hover highlight
	     ;; would not repaint until a button state change.
	     (let-values (((changed obj) (updater mb mb-mode x y)))
	     (when changed (set! *refresh* #t)))
	     ))) ;; I.e. something changed
	   ;;(thread-sleep! 0.1)
      (unless (window-should-close?)
	(loop)))
    (close-window)))

)
