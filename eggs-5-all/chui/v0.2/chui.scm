;;; mattsgui: Matt's reusable graphical user interface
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

(module chui
	*
	
(import scheme
	chicken.base
	chicken.file
	chicken.file.posix
	chicken.string
	chicken.pretty-print
	chicken.gc
	chicken.condition
	chicken.time
	chicken.keyword
	
	;; srfi-4 ;; only needed (so far) for raylib
	srfi-1
	srfi-13
	srfi-18
	
	matchable
	typed-records
	)

(define (plus . params)
  (apply + params))

(include "widgets.scm")
(include "layout.scm")
(include "style.scm")
(include "tree-atlas-data.scm")	; embedded tree-atlas PNG bytes

;; (define plus +)

;; giving default names to some instances (eg buttons) can be handy,
;; especially for debugging

(define *last-nums* '())
(define *default-slider-width*   15)
(define *default-slider-height* 200)

(define default-draw-proc   (make-parameter #f)) ;; proc to draw widgets
(define image-load-proc     (make-parameter #f)) ;; proc to load an image and return w/h

;; tree widget atlas: a horizontal strip of equal-size tiles (PNG).
;; atlas-tile-proc loads tile N and stores a backend handle in the
;; object's content slot, returning the tile w/h (like image-load-proc
;; but crops a single tile out of the strip).
(define tree-atlas-path     (make-parameter "data/chui-tree-atlas.png"))
;; embedded copy of the atlas PNG (see tree-atlas-data.scm).  Backends
;; try the file at tree-atlas-path first, then fall back to these bytes,
;; so a missing cwd-relative file no longer silently drops the tiles.
;; Set to #f to disable the fallback.
(define tree-atlas-bytes    (make-parameter tree-atlas-png-bytes))
(define atlas-tile-proc     (make-parameter #f))
(define draw-canvas-proc    (make-parameter #f))

;; backend clip: proc x y w h thunk -> runs thunk with drawing clipped
;; to the rect.  Backends that don't provide one fall back to unclipped
;; drawing (see with-clip below).
(define with-clip-proc      (make-parameter #f))

(define (with-clip x y w h thunk)
  (let ((cp (with-clip-proc)))
    (if cp (cp x y w h thunk) (thunk))))
;; (define char-pix-height     (make-parameter 20)) ;; aprox height of text in pix
;; (define pix-per-char        (make-parameter 10)) ;; aprox pix per char
(define text-margin         (make-parameter 4))

;; objtype is symbol
(define (get-next-name objtype)
  (let* ((num (plus (or (alist-ref objtype *last-nums*)
		     0) 1)))
    (set! *last-nums* (alist-update objtype num *last-nums*))
    (string->symbol (conc objtype num))))

;; some params
;;
;; width, height, expand
;;

(defstruct guiobj
  objtype
  title
  name
  ((params '()) : list)   ;; an alist
  ((style '()) : list)    ;; computed style alist (see style system below);
                          ;; keys may be symbols (fg-color) or lists for
                          ;; state-qualified values ((hover face-color))
  ((children '()) : list)
  (content #f)            ;; used by widgets as appropriate
  (parent #f)
  x                       ;; the system will fill these in
  y
  w
  h
  ((value 0) : number)   ;; slider value, percentage 0-1
  var1x                  ;; x and y var used by a some widgets
  var1y                  ;; for widget specific purposes
  action
  ((wstate 'normal) : symbol) ;; expanded, collapsed (for trees) etc.
  ((active #t)  : boolean) ;; use to disable a widget
  ((muted #f)   : boolean) ;; use to mute (appear similar to disabled but not disabled)
  ((changed #t) : boolean)
  drawproc
  ;; drawproc guiobj,state where state=active,inactive,hover,clicked and
  ;;
  )

;; set this to the text box last clicked on for editing
;;
(define *current-text-receiver* #f)

;; the widget the mouse is currently over; `show` draws it in 'hover state
;; so a full refresh (refresh-gui) doesn't wipe the hover highlight.
;;
(define *hovered-widget* #f)

(define *widgets-needing-redraw* '())

(define (add-widgets-for-redraw . objs)
  (set! *widgets-needing-redraw* (append *widgets-needing-redraw* objs)))

;; search objects for textboxes, go up as many as up-level levels
;;
;; NOTE: because zboxes and tabs keep visible widgets in children we
;;       don't need to do anything special when searching for
;;       textboxes, just work down the hierarchy and find all that are
;;       children, sort by name and deduplicate
;;
(define (get-visible-text-boxes obj #!optional (found-boxes-in '()))
  (let loop ((found-boxes found-boxes-in)
	     (tail (guiobj-children obj)))
    (if (null? tail)
	(reverse found-boxes)
	(let ((curr-obj (car tail)))
	  (if (eq? (guiobj-objtype curr-obj) 'textbox)
	      (loop (cons curr-obj found-boxes)
		    (cdr tail))
	      (loop found-boxes
		    (append (guiobj-children curr-obj) (cdr tail))))))))

(define (get-next-textbox obj)
  (let ((curr-obj-name (guiobj-name obj))
	(text-boxes    (get-visible-text-boxes *topwidget*)))
    (let loop ((boxes text-boxes))
      (if (null? boxes) ;; at the end of the list, should not happen
	  (begin
	    (print "ERROR: "curr-obj-name", not found")
	    (car text-boxes))
	  (let ((box (car boxes))
		(rem (cdr boxes)))
	    (if (eq? (guiobj-name box) curr-obj-name)
		(if (null? rem)
		    (car text-boxes) ;; start at beginning again
		    (car rem))
		(loop rem)))))))

;; needed?
(define (get-top-parent obj)
  (let ((parent (guiobj-parent obj)))
    (if parent
	(get-top-parent obj)
	obj)))

;; this is not going to work if we want to have multiple
;; panes in use
;;
(define *topwidget* #f)

(define (insert-char-at-cursor obj key-or-string)
  (let* ((title      (guiobj-title obj))
	 (len        (string-length title))
	 (char-str   (if (string? key-or-string)
			 key-or-string
			 (make-string 1 (integer->char key-or-string))))
	 (cursor-pos (guiobj-value obj))
	 (new-title  (if (>= cursor-pos len)
			 (string-append title char-str)
			 (let* ((before-str (string-take title cursor-pos))
				(after-str  (string-take-right
					     title
					     (- len cursor-pos))))
			   (string-append
			    before-str
			    char-str
			    after-str)))))
    (guiobj-value-set! obj (plus cursor-pos 1))
    (guiobj-changed-set! obj #t)
    (guiobj-title-set! obj new-title)
    (when (and (eq? (guiobj-objtype obj) 'listbox)
	       (listbox-editing? obj))
      (listbox-prefix-match! obj))
    obj))

(define (move-cursor-left obj)
  (if (and (eq? (guiobj-objtype obj) 'matrix)
	   (not (eq? (guiobj-wstate obj) 'editing)))
      (matrix-move-selection obj -1 0)
      (guiobj-value-set!
       obj
       (max 0 (- (guiobj-value obj) 1)))))

(define (move-cursor-right obj)
  (if (and (eq? (guiobj-objtype obj) 'matrix)
	   (not (eq? (guiobj-wstate obj) 'editing)))
      (matrix-move-selection obj 1 0)
      (guiobj-value-set!
       obj
       (min (string-length (guiobj-title obj))
	    (plus (guiobj-value obj) 1)))))

;; vertical movement: matrix/listbox selection
(define (move-cursor-up obj)
  (cond
   ((eq? (guiobj-objtype obj) 'matrix)
    (matrix-move-selection obj 0 -1))
   ((eq? (guiobj-objtype obj) 'listbox)
    (unless (eq? (guiobj-wstate obj) 'editing)
      (listbox-move-selection obj -1)))))

(define (move-cursor-down obj)
  (cond
   ((eq? (guiobj-objtype obj) 'matrix)
    (matrix-move-selection obj 0 1))
   ((eq? (guiobj-objtype obj) 'listbox)
    (unless (eq? (guiobj-wstate obj) 'editing)
      (listbox-move-selection obj 1)))))

;; backends call this on Escape/Enter: commits a pending matrix or
;; listbox edit and releases the text receiver
(define (end-text-editing)
  (when *current-text-receiver*
    (case (guiobj-objtype *current-text-receiver*)
      ((matrix) (matrix-commit-edit! *current-text-receiver*))
      ((listbox) (listbox-commit-edit! *current-text-receiver*)))
    (set! *current-text-receiver* #f)))

(define (move-to-next-textbox)
  (when (and *current-text-receiver*
	     (eq? (guiobj-objtype *current-text-receiver*) 'matrix))
    (matrix-commit-edit! *current-text-receiver*)
    (set! *current-text-receiver* #f))
  (when *current-text-receiver*
    (let ((next-box (get-next-textbox *current-text-receiver*)))
      (set! *current-text-receiver* next-box))))

;; operations:
;;   backspace - remove char to left of cursor
;;   delete    - remove char at cursor
;;   
(define (edit-title obj operation) ;; deletes char to left of cursor
  (let* ((cursor-pos (guiobj-value obj))
	 (title      (guiobj-title obj))
	 (before-str (string-take title cursor-pos))
	 (len        (string-length title))
	 (after-str  (if (> len cursor-pos) ;; VERIFY THIS!
			 (string-take-right title (- len cursor-pos))
			 "")))
    (case operation
      ((backspace)
       (when (> cursor-pos 0)
	 (let* ((new-before-str (string-take before-str (- cursor-pos 1))))
	   (guiobj-title-set! obj (string-append new-before-str after-str))
	   (guiobj-value-set! obj (- (guiobj-value obj) 1)))))
      ((delete)
       (when (> len cursor-pos) ;; nothing at/after cursor: no-op
	 (let* ((after-str-len (string-length after-str))
		(new-after-str (string-take-right after-str (- after-str-len 1))))
	   (guiobj-title-set! obj (string-append before-str new-after-str))))))))
			   
;;======================================================================
;; Utilities
;;======================================================================

(define (to-int val)
  (inexact->exact (round val)))
  
(define (get-param obj key)
  (let ((params  (guiobj-params obj)))
    ;; (print "key: "key", params: "params)
    (alist-ref key params)))

(define (set-param obj key val)
  (guiobj-params-set!
   obj
   (alist-update key val (guiobj-params obj))))

(define (del-param obj key)
  (guiobj-params-set!
   obj
   (alist-delete key (guiobj-params obj))))

;;======================================================================
;; Layout dirty tracking
;;======================================================================
;; Set when widget structure, hierarchy, or dimensions change so the
;; backend knows whether re-place is required.
;; Repaints from hover/click state changes do not set this flag.
(define *layout-dirty* #t)

(define (request-layout! #!optional (obj *topwidget*))
  (set! *layout-dirty* #t)
  (when obj
    (set-param obj 'layout-dirty #t)))

(define (layout-dirty? #!optional (obj *topwidget*))
  (or *layout-dirty*
      (and obj (get-param obj 'layout-dirty))))

(define (clear-layout-dirty! #!optional (obj *topwidget*))
  (set! *layout-dirty* #f)
  (when obj
    (del-param obj 'layout-dirty)))

;;======================================================================
;; Cooperative / deterministic threading (opt-in)
;;======================================================================
;; Filters timer interrupts (SIGALRM, reason 255) out of ##sys#interrupt-hook
;; so green threads switch only at explicit yield points (thread-yield!,
;; thread-sleep!, I/O waits). Prevents thread switches during drawing or
;; event processing passes, eliminating timer jitter in GUI applications.
(define *default-interrupt-hook* ##sys#interrupt-hook)

(define (cooperative-threads! #!optional (val #t))
  (set! ##sys#interrupt-hook
    (if val
        (lambda (reason state)
          (let loop ((reason reason))
            (if (eq? 255 reason)
                (loop (##core#inline "C_i_pending_interrupt" #f))
                (*default-interrupt-hook* reason state))))
        *default-interrupt-hook*))
  val)

(define deterministic-threads cooperative-threads!)
(define (disable-timer-interrupts) (cooperative-threads! #t))
(define (enable-timer-interrupts)  (cooperative-threads! #f))
     
(define (guiobj->alists obj)
  (let* ((children (map guiobj->alists (guiobj-children obj))))
    (alist-update 'children children (guiobj->alist obj))))

(define (xy-in-rect x y x0 y0 x1 y1)
  (and (>= x x0)
       (<= x x1)
       (>= y y0)
       (<= y y1)))

;; Widget utils

(define (find-by-name obj name)
  (if (eq? (guiobj-name obj) name)
      obj
      (let loop ((children (guiobj-children obj)))
	(if (null? children)
	    #f
	    (let* ((child    (car children))
		   (found    (find-by-name child name)))
	      (if found
		  found
		  (loop (cdr children))))))))
	
(define (find-by-title obj title)
  (if (equal? (guiobj-title obj) title)
      obj
      (let loop ((children (guiobj-children obj)))
	(if (null? children)
	    #f
	    (let* ((child    (car children))
		   (found    (find-by-title child title)))
	      (if found
		  found
		  (loop (cdr children))))))))
	

;;======================================================================
;; Color library
;;======================================================================

;; create a small library of often needed colors,
;;
(define native-color-number-type (make-parameter 'float)) ;; or 'int
;; native color proc takes R G B and returns a color record
(define native-color-proc (make-parameter #f))

;; (0.1 0.1 0.1) => (26 26 26)
(define (color-floats->ints colornums)
  (map (lambda (innum)
	 (inexact->exact (round (* innum 255))))
       colornums))

(define (color-ints->floats colornums)
  (map (lambda (innum)
	 (/ innum 255.0))
       colornums))

;; USER COLOR CONVENTION: triples in user code (style sheets,
;; set-style!, chrome-color, matrix-cell-color-set!) are ints 0-255.
;; Scale to the backend's native number type here, at the single
;; point where a raw triple reaches native-color-proc. A triple with
;; any non-integer component is treated as already-normalized floats
;; 0.0-1.0 (legacy acceptance).
(define (normalize-color-triple triple)
  (let ((nums (mx-take triple 3)))
    (if (every integer? nums)
	(if (eq? (native-color-number-type) 'int)
	    nums
	    (color-ints->floats nums))
	(if (eq? (native-color-number-type) 'int)
	    (color-floats->ints nums)
	    nums))))

(define *colors* '())

;; our library is stored as three floats 0-1.0 in value
;; and converted at run time to the needed representation
(define (setup-color-library)
  (assert (native-color-proc) "FATAL: a handler for a native color procedure is required")
  (let* ((library-colors
	  '(
	    ;; color library, add commonly used colors here
	    (white         1.0  1.0  1.0)
 	    (black         0.0  0.0  0.0)
	    
	    (blue          0.0  0.0  1.0)
	    (blue-green    0.0  0.4  0.3)
	    (dark-blue     0.0  0.0  0.5)

	    (brown         0.3  0.2  0.1)

	    (dark-green    0.0  0.5  0.0)
	    (green         0.0  1.0  0.0)
	    (weak-green    0.8  1.0  0.8)
	    (light-green   0.5  1.0  0.5)

	    (grey-0.9      0.9  0.9  0.9)
	    (dark-grey     0.8  0.8  0.8)
	    (grey-0.7      0.7  0.7  0.7)
	    (grey          0.6  0.6  0.6)
	    (medium-grey   0.5  0.5  0.5)
	    (light-grey    0.4  0.4  0.4)
	    (grey-0.3      0.3  0.3  0.3)
	    (grey-0.2      0.2  0.2  0.2)
	    (grey-0.1      0.1  0.1  0.1)
	    
	    (dark-red      0.5  0.0  0.0)
	    (red           1.0  0.0  0.0)

	    ;; GUI chrome colors (buttons/tabs)
	    (light-gray    0.9  0.9  0.9)
	    (tab-highlight 1.0  1.0  1.0)
	    (tab-shadow    0.7  0.7  0.7)
	    (hover-blue    0.8  0.88 1.0) ;; subtle tint so hover is obvious
	    
	    ))
	 (native-num-type  (native-color-number-type)) ;; 'float or 'int
	 (cproc         (native-color-proc))
	 (cdat  (map (lambda (cdat)
		       (match cdat
			 ((name . rgb-nums)
			  (cons name
				(apply cproc
				       (case native-num-type
					 ((float) rgb-nums)
					 ((int)(color-floats->ints rgb-nums))
					 ;; ((u8vec)
					 ;;  (list->u8vector
					 ;;   (color-floats->ints rgb-nums)))
					 (else rgb-nums)))))
			 (else
			  (print "Bad record "cdat
				 ", should be (name R G B), where R, G and B"
				 " are a float between 0 and 1.0"))))
		     library-colors)))
    (set! *colors* cdat)))

(define (get-color name)(alist-ref name *colors*))

(define (button-shades base-rgba #!optional (offset 40))
  (let* ((r (car base-rgba))
         (g (cadr base-rgba))
         (b (caddr base-rgba))
         (a (cadddr base-rgba)))
    (let ((highlight (list (min 255 (+ r offset))
                           (min 255 (+ g offset))
                           (min 255 (+ b offset))
                           a))
          (shadow    (list (max 0 (- r offset))
                           (max 0 (- g offset))
                           (max 0 (- b offset))
                           a)))
      (values highlight shadow))))

;;======================================================================
;; Style system (CSS-like, see PLAN_STYLES.md)
;;
;; Style keys (symbols) used by the core draw procs:
;;   fg-color      text color
;;   bg-color      face/background color (textbox bg, matrix bg, label face)
;;   edge-color    outline color (overrides the state edge color)
;;   face-color    face color (overrides the state face color)
;;   shadow-color  shadow color (overrides the state shadow color)
;;   font          a font-record (see below)
;;
;; State-qualified values are stored with list keys:
;;   ((hover face-color)) ((clicked edge-color)) etc.
;;
;; Lookup order: params (escape hatch, highest) > computed style
;; (state-qualified first, then plain) > caller's default.
;;======================================================================

(define (get-style obj key #!optional (state #f) (default #f))
  (or (get-param obj key)
      (let ((style (guiobj-style obj)))
	;; NOTE: alist-ref uses eq? on keys, so list keys
	;; ((state key)) need assoc
	(or (and state
		 (let ((hit (assoc (list state key) style)))
		   (and hit (cdr hit))))
	    (alist-ref key style)))
      default))

(define (set-style! obj key val)
  (guiobj-style-set! obj (alist-update key val (guiobj-style obj)))
  (guiobj-changed-set! obj #t)
  obj)

;; resolve a style color value to a native color.  The value may be a
;; color-library name (symbol) or an (r g b) triple.  Falls back to
;; the default name when unset.
(define (style-color obj key #!optional (state #f) (default-name 'black))
  (let ((v (get-style obj key state #f)))
    (cond
     ((not v) (get-color default-name))
     ((symbol? v)
      (let ((tok (resolve-color-token v)))
	(if (and tok (>= (length tok) 3) (every number? (mx-take tok 3)))
	    (apply (native-color-proc) (normalize-color-triple tok))
	    (or (get-color v) (get-color default-name)))))
     ((and (list? v) (>= (length v) 3)
	   (every number? (mx-take v 3)))
      (apply (native-color-proc) (normalize-color-triple v)))
     (else (get-color default-name)))))

;; --- fonts ---------------------------------------------------------
;;
;; A font-record names a font abstractly; each backend compiles it to
;; a native handle via font-resolve-proc (path size -> native font).
;; Backends should cache per (path size) so resolution is cheap.
;; A #f font everywhere means "the backend's default font" and keeps
;; every existing backend working unchanged.

(defstruct font-record
  path     ;; string path to font file, or #f = backend default
  (size 16)
  (style 'normal))  ;; 'normal 'bold 'italic (v1: informational)

(define font-resolve-proc (make-parameter #f)) ;; proc path size -> native font
(define default-font      (make-parameter #f)) ;; backend's default font

;; cache of resolved fonts, keyed on the font-record
(define *resolved-fonts* '())

;; resolve a widget's font to a native font (or #f = backend default).
;; Pass #f to mean "default" regardless of style.
(define (resolve-widget-font obj)
  (let ((fr (get-style obj 'font)))
    (cond
     ((not fr) #f)
     ((not (font-resolve-proc)) #f) ;; backend has no font support
     (else
      (let ((hit (assoc fr *resolved-fonts*)))
	(if hit
	    (cdr hit)
	    (let ((native ((font-resolve-proc) (font-record-path fr)
					   (font-record-size fr))))
	      (set! *resolved-fonts* (cons (cons fr native)
					  *resolved-fonts*))
	      native)))))))

;;======================================================================
;; Text
;;======================================================================

(defstruct text
  str
  w
  h
  style)

(defstruct textstyle
  font
  fontsize
  fg-color
  bg-color
  fontstyle)

;; returns width height of txt (default proc)
;; the optional font arg is ignored by the default proc
(define (get-text-width-height txt #!optional (font #f))
  (values
   (plus (* 10 (string-length txt))
	 (* 2 (text-margin)))
   (plus (* 2 (text-margin)) 20)
   ))

(define text-width-height-proc (make-parameter get-text-width-height))

;; measure text, passing an optional native font.  Back-compat: if the
;; installed proc only accepts one argument (an older backend), the
;; arity error is caught and the proc is retried without the font.
(define (measure-text txt #!optional (font #f))
  (let ((proc (text-width-height-proc)))
    (if font
	(handle-exceptions ex (proc txt)   ;; handler: retry without font
	  (proc txt font))
	(proc txt))))

;; wrap the backend's draw-string-proc so it can take an optional
;; native font; old 4-arg backends keep working via the retry.
(define (make-font-aware-draw-str)
  (let ((base (draw-string-proc)))
    (lambda (x y t color #!optional (font #f))
      (if font
	  (handle-exceptions ex (base x y t color)  ;; handler: no font
	    (base x y t color font))
	  (base x y t color)))))


;;======================================================================
;; The widgets
;;======================================================================

(define (label title #!key (params '())(name #f))
  (let ((obj (make-guiobj objtype: 'label title: title
			    params: params)))
    (guiobj-name-set! obj (or name (get-next-name 'l)))
    obj))

(define (button title #!key (params '())(action #f)(drawproc #f)
		(name #f))
  (make-guiobj objtype: 'button title: title
	       params: params
	       action: action
	       name: (or name (get-next-name 'b))
	       drawproc: drawproc
	       )) ;; b for button

(define (guiobj-with-children objtype children #!key (name #f)(title #f))
  (let* ((myobj (make-guiobj objtype: objtype
			     children: children
			     name: (or name (get-next-name objtype)))))
    ;; (if name  (guiobj-name-set! myobj name))
    (if title (guiobj-title-set! myobj title))
    (for-each (lambda (child)
		;; (print (guiobj->alist child))
		(guiobj-parent-set! child myobj))
	      children)
    myobj))

;; use this for setting titles of vbox, hbox, tabs etc
;;
;;    (title! "tab1" (vbox
;;                    (button "pushme")))
;;                 
(define (title! title obj)
  (guiobj-title-set! obj title)
  (request-layout! obj)
  obj)

(define (vbox . children)
  (guiobj-with-children 'vbox children))

(define (hbox . children)
  (guiobj-with-children 'hbox children))

;; (frame "settings" child1 child2 ...)     IUP-style group box
;; (frame "settings" margin: 10 child1 ...) inner padding override
;; (frame "settings" width: 300 child1 ...)  fixed outer width/height
;;
;; Draws a border rectangle with the title at the upper left
;; overlapping (and broken into) the top border. Children are
;; laid out inside the rectangle like a vbox.
;;
;; Chicken has no #!key + rest args, so keyword options are parsed
;; off the arg list by hand; they may appear anywhere among the
;; children.
;;
(define (frame title . args)
  (let parse ((params '()) (children '()) (rest args))
    (cond
      ((null? rest)
       (let ((obj (title! title (guiobj-with-children 'frame (reverse children)))))
         (unless (null? params) (guiobj-params-set! obj params))
         obj))
      ((keyword? (car rest))
       (let ((k (string->symbol (keyword->string (car rest))))
	     (v (if (pair? (cdr rest))
		    (cadr rest)
		    (error "frame: missing value for keyword" (car rest)))))
	 (parse (cons (cons k v) params) children (cddr rest))))
      (else
       (parse params (cons (car rest) children) (cdr rest))))))

;; Maybe put zbox children in content slot
;; and the first child in children list
;; then treat zbox as vbox
;;
(define (zbox . children)
  ;; set the parent for all children using guiobj-with-children
  ;; TODO NOTE: rename guiobj-with-children
  (let* ((obj (guiobj-with-children 'zbox children)))
    (guiobj-content-set! obj children)
    (if (not (null? children))(guiobj-children-set! obj (list (car children))))
    obj))

(define (zbox-add obj newchild)
  (guiobj-parent-set! newchild obj)
  (guiobj-content-set! obj
		       (append (guiobj-content obj)
			       (list newchild)))
  (if (null? (guiobj-children obj))
      (guiobj-children-set! obj (list newchild)))
  (request-layout! obj)
  obj)

(define (zbox-select obj n)
  (let* ((content (guiobj-content obj))
	 (choosen (if (and (list? content)
			   (< n (length content)))
		      (list-ref content n)
		      '())))
    (guiobj-children-set! obj (list choosen))
    (guiobj-changed-set! obj #t)
    (guiobj-changed-set! choosen #t)
    (request-layout! obj)
    ;; (show choosen) - flashes the new and then redraws the default
    obj))

(define (gridbox cols rows . children)
  (guiobj-with-children 'gridbox children))

       

;; clipbox
;;
(define (clipbox content
		 #!key
		 (params '())
		 (action #f)
		 (drawproc #f)
		 (name #f)
		 (width 300)
		 (height 400))
  (let* ((obj (make-guiobj objtype: 'clipbox params: params
			   action: action
			   name: (or name (get-next-name 's))
			   drawproc: drawproc
			   content: content
			   width: width
			   height: height)))
    (add-child obj content)
    (guiobj-parent-set! content obj)
    obj))

;; Usage: (scrollbox (vbox ...)) ;; pass in a vbox, hbox, zbox or tabs
;;
;;   when drawn it calculates the size of the content, looks at
;;   available space and decides if horizontal, vertical or both
;;   scrollbars are needed and populates the children with:
;;     (vbox
;;       (hbox content vslider)
;;       hslider)
;;
(define (scrollbox content
		   #!key (orientation 'both) ;; 'left, 'right, top, bottom
		   (params '())(action #f)(drawproc #f)
		   (name #f)
		   (width 300)
		   (height 400))
  ;; overload title with orientation
  (make-guiobj objtype: 'scrollbox title: orientation params: params
	       action: action
	       name: (or name (get-next-name 's))
	       drawproc: drawproc
	       content: content
	       width: width
	       height: height))

;; initpath (("a" "b" "c" "d")("a" "b" "f" "g")...)
;; future enhancement would be to compact the paths
;;          (("a" "b" ("c" "d")("f" "g"))...) or something like that
;;
#;(define (treebox title #!key (params '())(action #f)
		 (name #f)(drawproc #f)(initpath #f))
  (let* ((tb (make-guiobj objtype: 'treebox
			  children: '()
			  title: title
			  params: params
			  action: action
			  name: (or name (get-next-name 't))
			  drawproc: drawproc)))
    (if initpath
	(for-each
	 (lambda (path)
	   (treebox-add-node tb path))
	 initpath))
    tb))


;; find child by title, consider merging with find-by-title
;;
(define (get-child-by-title obj title)
  (let ((matching-children (filter (lambda (o)(equal? title (guiobj-title o)))
				   (guiobj-children obj))))
    (cond
     ((null? matching-children) #f)
     ((> (length matching-children) 1)
      (print "WARNING: multiple same-name path nodes, behavior not trustworthy!")
      (car matching-children))
     (else (car matching-children)))))

;; find 
(define (get-content-by-title obj title)
  (let ((matching-content (filter (lambda (o)(equal? title (guiobj-title o)))
				   (guiobj-content obj))))
    (cond
     ((null? matching-content) #f)
     ((> (length matching-content) 1)
      (print "WARNING: multiple same-name path nodes, behavior not trustworthy!")
      (car matching-content))
     (else (car matching-content)))))

;; (tree-add-node obj '("the" "path" "goes" "here"))
;; nodes are added to the content slot list
;; and the children are created by a call to populate-treenode.
;; As nodes are folded or unfolded the children are
;; rebuilt, also with populate-treenode
;;
;; (define (treebox-add-node obj path)
;;   ;; (print "treebox-add-node "path) ;; (guiobj->alist obj))
;;   (if (not (null? path)) ;; we are done if path is null
;;       (let* ((node-name (car path))
;; 	     (rem       (cdr path))
;; 	     (node      (or (get-child-by-title obj node-name)
;; 			    (add-child obj (treenode node-name)))))
;; 	(if (not (null? rem))(tree-add-node node rem))))
;;   obj)



#;(define (populate-treebox obj)
  (for-each populate-treenode (guiobj-children obj))
  obj)

;; (textbox "name")
;; (textbox "" password: #t)  -- displays * for each char typed;
;;   (guiobj-title obj) still returns the real text.
;;
(define (textbox title #!key (params '())(action #f)(drawproc #f)
		 (name #f)(password #f))
  (make-guiobj objtype: 'textbox
	       title: title
	       value: (string-length title) ;; put the cursor at the end of the string
	       params: (if password (cons '(password . #t) params) params)
	       action: action
	       name: (or name (get-next-name 'tb))
	       drawproc: drawproc))

;;======================================================================
;; checkbox / radiobutton / radiogroup
;;
;;   (checkbox "subscribe" checked: #t
;;             action: (lambda (o) (print (checkbox-checked? o))))
;;
;;   (radiogroup
;;    (radiobutton "small")
;;    (radiobutton "large" checked: #t))
;;
;; Checked state lives in the numeric value slot: 1 = on, 0 = off.
;; A radiogroup is a vbox of radiobuttons; clicking a member selects
;; it and deselects the others.  The group's value slot holds the
;; index of the selected child (-1 = none).  action is called as
;; (action obj) on the clicked button; the group's action (if any)
;; is called as (action group selected-obj).
;;======================================================================

(define (checkbox title #!key (params '()) (checked #f) (action #f)
		  (drawproc #f) (name #f))
  (make-guiobj objtype: 'checkbox title: title
	       params: params
	       value: (if checked 1 0)
	       action: action
	       name: (or name (get-next-name 'cb))
	       drawproc: drawproc))

(define (radiobutton title #!key (params '()) (checked #f) (action #f)
		     (drawproc #f) (name #f))
  (make-guiobj objtype: 'radiobutton title: title
	       params: params
	       value: (if checked 1 0)
	       action: action
	       name: (or name (get-next-name 'rb))
	       drawproc: drawproc))

(define (radiogroup . children)
  (let ((obj (guiobj-with-children 'radiogroup children)))
    (guiobj-value-set! obj -1)
    ;; adopt an already-checked child as the initial selection
    (let loop ((i 0) (tail children))
      (unless (null? tail)
	(when (> (guiobj-value (car tail)) 0) (guiobj-value-set! obj i))
	(loop (+ i 1) (cdr tail))))
    obj))

(define (checkbox-checked? obj) (> (guiobj-value obj) 0))

(define (checkbox-toggle! obj)
  (guiobj-value-set! obj (if (checkbox-checked? obj) 0 1))
  (guiobj-changed-set! obj #t)
  obj)

(define (radiogroup-selected group)
  (let ((i (guiobj-value group)))
    (and (>= i 0) (< i (length (guiobj-children group)))
	 (list-ref (guiobj-children group) i))))

(define (radiogroup-select! group obj)
  (let loop ((i 0) (tail (guiobj-children group)))
    (unless (null? tail)
      (let ((child (car tail)))
	(guiobj-value-set! child (if (eq? child obj) 1 0))
	(guiobj-changed-set! child #t)
	(when (eq? child obj) (guiobj-value-set! group i)))
      (loop (+ i 1) (cdr tail))))
  (guiobj-changed-set! group #t)
  obj)

;; NOTE: If scrollbox behaves as a hbox then the first hbox could be
;;       eliminated
;;
(define (populate-scrollbox obj)
  (let* ((content-vbox (guiobj-content obj)))
    (add-child
     obj
     (hbox
      (vbox
       (clipbox content-vbox)
       (vslider))
      #;hslider))))

;;======================================================================
;; matrix — a grid of editable text cells (iupmatrix-inspired)
;;
;;   (matrix titles: '("Name" "Qty")
;;           data: '(("apple" "3") ("pear" "7"))
;;           params: '((cell-width . 90) (cell-height . 24)))
;;
;; cell store lives in the content slot: list of row-lists of strings.
;; selection is (var1x=col, var1y=row); wstate 'editing while a cell
;; is being edited, with title holding the scratch buffer and value
;; the caret index (so the shared text-editing procs work unchanged).
;; action is called as (action obj event r c), event: 'select 'edit
;; 'commit.
;;======================================================================

;; srfi-1 list-take/list-take-right are not in every egg version;
;; small local equivalents
(define (mx-take lst n)
  (if (or (<= n 0) (null? lst)) '() (cons (car lst) (mx-take (cdr lst) (- n 1)))))
(define (mx-take-right lst n)
  (reverse (mx-take (reverse lst) n)))

(define (matrix #!key (titles '()) (data '()) (params '())
	(action #f) (drawproc #f) (name #f) (visible-rows #f))
  (let ((p (alist-update 'titles titles
			 (alist-update 'show-titles (not (null? titles))
			   (alist-update 'visible-rows visible-rows
					 params)))))
    (let ((obj (make-guiobj objtype: 'matrix
			    title: ""
			    params: p
			    action: action
			    content: (map (lambda (row) (map ->string row)) data)
			    name: (or name (get-next-name 'mx))
			    drawproc: drawproc)))
      (when visible-rows
	;; auto vslider child: drives the scroll offset
	(add-child
	 obj
	 (vslider name: (string->symbol
			 (conc (guiobj-name obj) '-vs))
		  action:
		  (lambda (s)
		    (matrix-scroll! obj (guiobj-value s))))))
      obj)))

(define (matrix-data obj) (guiobj-content obj))

(define (matrix-data-set! obj rows)
  (guiobj-content-set! obj
		       (map (lambda (row) (map ->string row)) rows))
  (guiobj-changed-set! obj #t)
  obj)

(define (matrix-num-rows obj) (length (guiobj-content obj)))

(define (matrix-num-cols obj)
  (let ((rows (guiobj-content obj)))
    (if (null? rows)
	(length (or (get-param obj 'titles) '()))
	(length (car rows)))))

(define (matrix-ref obj r c)
  (let ((rows (guiobj-content obj)))
    (and (>= r 0) (< r (length rows))
	 (let ((row (list-ref rows r)))
	   (and (>= c 0) (< c (length row))
		(list-ref row c))))))

;; pads with "" if r/c are beyond the current extent
(define (matrix-set! obj r c val)
  (let* ((rows (guiobj-content obj))
	 (nr   (max r (- (length rows) 1)))
	 (new-rows
	  (let loop ((i 0) (acc '()) (tail rows))
	    (if (> i nr)
		(reverse acc)
		(let* ((row (if (null? tail) '() (car tail)))
		       (rem  (if (null? tail) '() (cdr tail)))
		       (nc   (max c (- (length row) 1)))
		       (new-row
			(let loop2 ((j 0) (racc '()) (rtail row))
			  (if (> j nc)
			      (reverse racc)
			      (loop2 (+ j 1)
				     (cons (if (= i r) (->string val)
					       (if (null? rtail) "" (car rtail)))
					   racc)
				     (if (null? rtail) '() (cdr rtail)))))))
		  (loop (+ i 1) (cons new-row acc) rem))))))
    (guiobj-content-set! obj new-rows)
    (guiobj-changed-set! obj #t)
    obj))

(define (matrix-insert-row! obj r row)
  (let* ((rows (guiobj-content obj))
	 (r (max 0 (min r (length rows)))))
    (guiobj-content-set!
     obj
     (append (mx-take rows r)
	     (list (map ->string row))
	     (mx-take-right rows (- (length rows) r))))
    (guiobj-changed-set! obj #t)
    (request-layout! obj)
    obj))

(define (matrix-remove-row! obj r)
  (let ((rows (guiobj-content obj)))
    (when (and (>= r 0) (< r (length rows)))
      (guiobj-content-set! obj (append (mx-take rows r)
				       (mx-take-right rows (- (length rows) r 1))))
      (guiobj-changed-set! obj #t)
      (request-layout! obj))
    obj))

(define (matrix-insert-column! obj c #!optional (title ""))
  (let* ((titles (or (get-param obj 'titles) '()))
	 (show?  (get-param obj 'show-titles)))
    (when show?
      (set-param obj 'titles
		 (append (mx-take titles c) (list (->string title))
			 (mx-take-right titles (- (length titles) c)))))
    (guiobj-content-set!
     obj
     (map (lambda (row)
	    (append (mx-take row c) (list "")
		    (mx-take-right row (- (length row) c))))
	  (guiobj-content obj)))
    (guiobj-changed-set! obj #t)
    (request-layout! obj)
    obj))

(define (matrix-remove-column! obj c)
  (let ((titles (or (get-param obj 'titles) '())))
    (when (get-param obj 'show-titles)
      (set-param obj 'titles
		 (append (mx-take titles c)
			 (mx-take-right titles (- (length titles) c 1)))))
    (guiobj-content-set!
     obj
     (map (lambda (row)
	    (append (mx-take row c)
		    (mx-take-right row (- (length row) c 1))))
	  (guiobj-content obj)))
    (guiobj-changed-set! obj #t)
    (request-layout! obj)
    obj))

;; --- selection ---------------------------------------------------------

(define (matrix-selected-cell obj)
  (let ((c (guiobj-var1x obj)) (r (guiobj-var1y obj)))
    (if (and (number? c) (number? r)) (values r c) (values #f #f))))

(define (matrix-select-cell! obj r c)
  (guiobj-var1x-set! obj c)
  (guiobj-var1y-set! obj r)
  (guiobj-changed-set! obj #t)
  (let ((action (guiobj-action obj)))
    (when action (action obj 'select r c)))
  obj)

(define (matrix-move-selection obj dc dr)
  (let-values (((r c) (matrix-selected-cell obj)))
    (let* ((r0 (or r 0)) (c0 (or c 0))
	   (nr (max 0 (min (- (matrix-num-rows obj) 1) (+ r0 dr))))
	   (nc (max 0 (min (- (matrix-num-cols obj) 1) (+ c0 dc)))))
      (matrix-scroll-to-row! obj nr)
      (matrix-select-cell! obj nr nc))))

;; --- editing -----------------------------------------------------------

(define (matrix-editing? obj) (eq? (guiobj-wstate obj) 'editing))

(define (matrix-begin-edit! obj r c)
  (matrix-select-cell! obj r c)
  (let ((txt (or (matrix-ref obj r c) "")))
    (guiobj-title-set! obj txt)
    (guiobj-value-set! obj (string-length txt)))
  (guiobj-wstate-set! obj 'editing)
  (set! *current-text-receiver* obj)
  (guiobj-changed-set! obj #t)
  (let ((action (guiobj-action obj)))
    (when action (action obj 'edit r c)))
  obj)

(define (matrix-commit-edit! obj)
  (when (matrix-editing? obj)
    (let ((r (guiobj-var1y obj)) (c (guiobj-var1x obj)))
      (matrix-set! obj r c (guiobj-title obj))
      (guiobj-wstate-set! obj 'normal)
      (let ((action (guiobj-action obj)))
	(when action (action obj 'commit r c)))))
  obj)

(define (matrix-cancel-edit! obj)
  (when (matrix-editing? obj)
    (guiobj-wstate-set! obj 'normal))
  obj)

;; --- virtual scrolling ---------------------------------------------------
;;
;; With visible-rows set, the matrix draws only that many rows starting
;; at the scroll offset (param 'scroll-offset, a row index).  An auto
;; vslider child (first child) drives the offset; the app can also
;; call matrix-scroll! / matrix-scroll-to-row! directly.

(define (matrix-visible-rows obj) (get-param obj 'visible-rows))

(define (matrix-has-slider? obj) (get-param obj 'visible-rows))

(define (matrix-slider-width obj)
  (if (matrix-has-slider? obj)
      (or (get-param obj 'slider-width) *default-slider-width*)
      0))

(define (matrix-scroll-offset obj)
  (let ((vis (matrix-visible-rows obj)))
    (if (not vis)
	0
	(min (max 0 (or (get-param obj 'scroll-offset) 0))
	     (max 0 (- (matrix-num-rows obj) vis))))))

(define (matrix-set-scroll-offset! obj r)
  (set-param obj 'scroll-offset (matrix-scroll-offset
				 ;; clamp against the new value first
				 (begin (set-param obj 'scroll-offset r) obj)))
  (let ((vis (matrix-visible-rows obj))
	(vs (car (guiobj-children obj))))
    (when (and vis vs)
      (let* ((span (max 0 (- (matrix-num-rows obj) vis)))
	     (frac (if (> span 0)
		       (exact->inexact (/ (matrix-scroll-offset obj) span))
		       0.0)))
	(when (not (= (guiobj-value vs) frac))
	  (guiobj-value-set! vs frac)))))
  (guiobj-changed-set! obj #t)
  obj)

;; frac 0.0..1.0 of the scrollable range (what the slider reports)
(define (matrix-scroll! obj frac)
  (let* ((vis (or (matrix-visible-rows obj) (matrix-num-rows obj)))
	 (span (max 0 (- (matrix-num-rows obj) vis))))
    (matrix-set-scroll-offset!
     obj (to-int (* (min 1.0 (max 0.0 frac)) span)))))

(define (matrix-scroll-to-row! obj r)
  (let ((vis (or (matrix-visible-rows obj) (matrix-num-rows obj))))
    (cond
     ((< r (matrix-scroll-offset obj))
      (matrix-set-scroll-offset! obj r))
     ((>= r (+ (matrix-scroll-offset obj) vis))
      (matrix-set-scroll-offset! obj (+ 1 (- r vis))))
     (else obj))))

;; --- per-cell colors -----------------------------------------------------
;;
;; (matrix-cell-color-set! mx 3 1 'green)          bg only
;; (matrix-cell-color-set! mx 3 1 'red 'white)     bg + fg
;; color values: color-library symbol or (r g b) triple.
;; Stored in param 'cell-colors: alist ((r . c) bg fg).

(define (matrix-cell-color obj r c)
  (let ((hit (assoc (cons r c) (or (get-param obj 'cell-colors) '()))))
    (if hit (values (cadr hit) (caddr hit)) (values #f #f))))

(define (matrix-cell-color-set! obj r c #!optional (bg #f) (fg #f))
  (let* ((key    (cons r c))
	 (colors (or (get-param obj 'cell-colors) '()))
	 (entry  (list key bg fg))
	 (new    (if (assoc key colors)
		     (let loop ((tail colors) (acc '()))
		       (if (null? tail)
			   (reverse (cons entry acc))
			   (loop (cdr tail)
				 (if (equal? (caar tail) key)
				     acc
				     (cons (car tail) acc)))))
		     (cons entry colors))))
    (set-param obj 'cell-colors new)
    (guiobj-changed-set! obj #t)
    obj))

(define (matrix-cell-color-clear! obj r c)
  (set-param obj 'cell-colors
	     (filter (lambda (e) (not (equal? (car e) (cons r c))))
		     (or (get-param obj 'cell-colors) '())))
  (guiobj-changed-set! obj #t)
  obj)

;; --- geometry ----------------------------------------------------------

(define (matrix-cell-w obj)
  (or (get-param obj 'cell-width)
      (+ 12
	 (let* ((titles (or (get-param obj 'titles) '()))
		(nc (matrix-num-cols obj))
		(font (resolve-widget-font obj))
		(col-width
		 (lambda (col)
		   (max (call-with-values (lambda () (measure-text
					 (if (< col (length titles)) (list-ref titles col) "")
					 font))
			 (lambda (w h) w))
			(let loop ((rows (guiobj-content obj)) (b 0))
			  (if (null? rows)
			      b
			      (let* ((row (car rows))
				     (t (if (< col (length row))
					    (list-ref row col) ""))
				     (tw (call-with-values (lambda () (measure-text t font))
							   (lambda (w h) w))))
				(loop (cdr rows) (max b tw)))))))))
	   (let loop ((col 0) (best 0))
	     (if (>= col nc)
		 best
		 (loop (+ col 1) (max best (col-width col)))))))))

(define (matrix-cell-h obj)
  (or (get-param obj 'cell-height)
      (+ 8 (call-with-values (lambda () (measure-text "Mg" (resolve-widget-font obj)))
			     (lambda (w h) h)))))

(define (matrix-titles-h obj)
  (if (get-param obj 'show-titles) (matrix-cell-h obj) 0))

(define (matrix-cell-rect obj r c)
  (values (+ (guiobj-x obj) (* c (matrix-cell-w obj)))
	  (+ (guiobj-y obj) (matrix-titles-h obj)
	     (* (- r (matrix-scroll-offset obj)) (matrix-cell-h obj)))
	  (matrix-cell-w obj)
	  (matrix-cell-h obj)))

;; -> (values r c) or (values #f #f)
(define (matrix-cell-at obj x y)
  (let* ((w (matrix-cell-w obj)) (h (matrix-cell-h obj))
	 (th (matrix-titles-h obj))
	 (off (matrix-scroll-offset obj))
	 (nr (matrix-num-rows obj))
	 (drawn (min (or (matrix-visible-rows obj) nr) (- nr off))))
    (if (and (> w 0) (> h 0) (> drawn 0)
	     (xy-in-rect x y (guiobj-x obj) (+ (guiobj-y obj) th)
			 (+ (guiobj-x obj) (* (matrix-num-cols obj) w))
			 (+ (guiobj-y obj) th (* drawn h))))
	(let ((r (min (- nr 1)
		      (+ off (quotient (- y (+ (guiobj-y obj) th)) h)))))
	  (values r (quotient (- x (guiobj-x obj)) w)))
	(values #f #f))))

;; --- drawing -----------------------------------------------------------

(define (draw-matrix obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (let* ((cw (matrix-cell-w obj)) (ch (matrix-cell-h obj))
	 (th (matrix-titles-h obj))
	 (titles (or (get-param obj 'titles) '()))
	 (rows (guiobj-content obj))
	 (nr (matrix-num-rows obj))
	 (off (matrix-scroll-offset obj))
	 (vis (or (matrix-visible-rows obj) nr))
	 (sel-r (guiobj-var1y obj)) (sel-c (guiobj-var1x obj))
	 (editing (matrix-editing? obj))
	 (tm (text-margin)))
	 ;; bg/selection stop short of the auto-slider strip: the vslider
	 ;; child draws before the parent, so don't paint over it
	 (draw-filled-rec x y (- w (matrix-slider-width obj)) h
	 (style-color obj 'bg-color state 'white))
	 (when (and (number? sel-c) (number? sel-r)
	 (>= sel-r off) (< sel-r (+ off vis)))
	   (call-with-values
	 (lambda () (matrix-cell-rect obj sel-r sel-c))
	 (lambda (cx cy rw rh) (draw-filled-rec cx cy rw rh (style-color obj 'selection-color state 'hover-blue)))))
    (with-clip x (+ y th) w (- h th)
      (lambda ()
	;; draw only the visible window of rows
	(let rows-loop ((rs (let drop ((i 0) (tail rows))
			      (if (or (>= i off) (null? tail))
				  tail
				  (drop (+ i 1) (cdr tail)))))
		       (ri off))
	  (when (and (not (null? rs)) (< (- ri off) vis))
	    (let ((cy (+ y th (* (- ri off) ch))))
	      (let cells-loop ((cells (car rs)) (ci 0))
		(when (and (not (null? cells)) (< ci (matrix-num-cols obj)))
		  (call-with-values
		   (lambda () (matrix-cell-color obj ri ci))
		   (lambda (cbg cfg)
		     (when cbg
		       (draw-filled-rec (+ x (* ci cw)) cy cw ch
					(resolve-color-spec cbg 'white)))
		     (draw-str (+ x (* ci cw) tm) (+ cy tm) (car cells)
			       (or (resolve-color-spec cfg #f)
				   (style-color obj 'fg-color state 'black))
			       (resolve-widget-font obj))))
		  (cells-loop (cdr cells) (+ ci 1)))))
	    (rows-loop (cdr rs) (+ ri 1))))))
    (when (and (number? sel-c) (number? sel-r)
	       (>= sel-r off) (< sel-r (+ off vis)))
      (call-with-values
	(lambda () (matrix-cell-rect obj sel-r sel-c))
	(lambda (cx cy rw rh) (draw-rec cx cy rw rh (style-color obj 'grid-color state 'dark-grey) 1))))
    (when (and editing (number? sel-c) (number? sel-r))
      (call-with-values
	  (lambda () (matrix-cell-rect obj sel-r sel-c))
	(lambda (cx cy rw rh)
	  (let ((caret-x (+ cx tm (call-with-values
				      (lambda ()
					(measure-text (substring (guiobj-title obj)
								0
								(min (guiobj-value obj)
								     (string-length (guiobj-title obj))))
					(resolve-widget-font obj)))
				      (lambda (w h) w)))))
	    (draw-rec caret-x (+ cy 1) 2 (- rh 2) (style-color obj 'fg-color state 'black) 1)))))
    (when (> th 0)
      (draw-filled-rec x y w th (style-color obj 'title-bg-color state 'grey-0.9))
      (let loop ((col 0))
	(when (< col (length titles))
	  (draw-str (+ x (* col cw) tm) (+ y tm) (list-ref titles col)
		    (style-color obj 'title-fg-color state 'black)
		    (resolve-widget-font obj))
	  (loop (+ col 1)))))
    (let ((nc (matrix-num-cols obj)))
      (let loop ((col 0))
	(when (<= col nc)
	  (draw-rec (+ x (* col cw)) y 1 h (style-color obj 'grid-color state 'grey-0.7) 1)
	  (loop (+ col 1))))
      (let loop ((row 0))
	(when (<= row (min vis (- nr off)))
	  (draw-rec x (+ y th (* row ch)) w 1 (style-color obj 'grid-color state 'grey-0.7) 1)
	  (loop (+ row 1)))))
    (draw-rec x y w h (get-color 'tab-shadow) 1)))


;;======================================================================
;; listbox
;;
;;   (listbox '("one" "two" "three")
;;            visible-rows: 5      ;; optional: virtual scroll + slider
;;            editbox: #t          ;; combo behavior: type to filter/edit
;;            action: (lambda (o ev idx) ...))  ;; ev: select/edit/commit
;;
;; Selection index lives in the value slot (-1 = none). Items live in
;; content as a list of strings. With visible-rows an auto vslider
;; child (first child) drives param 'scroll-offset, same convention as
;; matrix. With editbox, typing filters/selects by prefix; Enter
;; commits the current text as a new selection match.
;;======================================================================

(define (listbox items #!key (params '()) (action #f) (drawproc #f)
		  (name #f) (visible-rows #f) (editbox #f) (selected #f))
  (let ((p (alist-update 'editbox (if editbox #t #f)
			 (alist-update 'visible-rows visible-rows params))))
    (let ((obj (make-guiobj objtype: 'listbox
			    title: ""
			    params: p
			    value: (or selected -1)
			    action: action
			    content: (map ->string items)
			    name: (or name (get-next-name 'lb))
			    drawproc: drawproc)))
      (when visible-rows
	(add-child
	 obj
	 (vslider name: (string->symbol
			 (conc (guiobj-name obj) '-vs))
		  action:
		  (lambda (s)
		    (listbox-scroll! obj (guiobj-value s))))))
      obj)))

(define (listbox-items obj) (guiobj-content obj))

(define (listbox-items-set! obj items)
  (guiobj-content-set! obj (map ->string items))
  (when (>= (guiobj-value obj) (length (guiobj-content obj)))
    (guiobj-value-set! obj -1))
  (guiobj-changed-set! obj #t)
  (request-layout! obj)
  obj)

(define (listbox-num-items obj) (length (guiobj-content obj)))

(define (listbox-selected obj) (guiobj-value obj))

(define (listbox-selected-item obj)
  (let ((i (guiobj-value obj)))
    (and (>= i 0) (list-ref (guiobj-content obj) i))))

(define (listbox-add-item! obj item)
  (guiobj-content-set! obj (append (guiobj-content obj) (list (->string item))))
  (guiobj-changed-set! obj #t)
  (request-layout! obj)
  obj)

(define (listbox-remove-item! obj index)
  (let ((items (guiobj-content obj)))
    (when (and (>= index 0) (< index (length items)))
      (guiobj-content-set!
       obj
       (let loop ((i 0) (tail items) (acc '()))
	 (cond
	  ((null? tail) (reverse acc))
	  ((= i index) (append (reverse acc) (cdr tail)))
	  (else (loop (+ i 1) (cdr tail) (cons (car tail) acc))))))
      (guiobj-value-set! obj -1))
    (guiobj-changed-set! obj #t)
    (request-layout! obj))
  obj)

(define (listbox-select! obj index)
  (let ((n (listbox-num-items obj)))
    (guiobj-value-set! obj
		       (if (and (>= index 0) (< index n)) index -1)))
  (listbox-scroll-to-row! obj (guiobj-value obj))
  (guiobj-changed-set! obj #t)
  (let ((action (guiobj-action obj)))
    (when action (action obj 'select (guiobj-value obj))))
  obj)

;; --- geometry --------------------------------------------------------------

(define (listbox-row-h obj)
  (or (get-param obj 'row-height)
      (+ 8 (call-with-values (lambda () (measure-text "Mg" (resolve-widget-font obj)))
			     (lambda (w h) h)))))

(define (listbox-visible-rows obj) (get-param obj 'visible-rows))

(define (listbox-has-slider? obj) (get-param obj 'visible-rows))

(define (listbox-slider-width obj)
  (if (listbox-has-slider? obj)
      (or (get-param obj 'slider-width) *default-slider-width*)
      0))

(define (listbox-scroll-offset obj)
  (let ((vis (listbox-visible-rows obj)))
    (if vis
	(min (max 0 (or (get-param obj 'scroll-offset) 0))
	     (max 0 (- (listbox-num-items obj) vis)))
	0)))

(define (listbox-set-scroll-offset! obj off)
  (let* ((vis (listbox-visible-rows obj))
	 (n (listbox-num-items obj))
	 (clamped (if vis (min (max 0 off) (max 0 (- n vis))) 0)))
    (set-param obj 'scroll-offset clamped)
    (when (listbox-has-slider? obj)
      (let ((vs (car (guiobj-children obj)))
	    (span (max 1 (- n vis))))
	(guiobj-value-set! vs (if (> span 0)
				  (exact->inexact (/ clamped span))
				  0.0))))
    (guiobj-changed-set! obj #t)
    clamped))

(define (listbox-scroll! obj frac)
  (let* ((vis (or (listbox-visible-rows obj) (listbox-num-items obj)))
	 (span (max 0 (- (listbox-num-items obj) vis))))
    (listbox-set-scroll-offset! obj (inexact->exact (round (* frac span))))))

(define (listbox-scroll-to-row! obj row)
  (when (and (number? row) (number? (listbox-visible-rows obj)))
    (let ((vis (listbox-visible-rows obj))
	  (off (listbox-scroll-offset obj)))
      (cond
       ((< row off) (listbox-set-scroll-offset! obj row))
       ((>= row (+ off vis)) (listbox-set-scroll-offset! obj (+ 1 (- row vis)))))))
  obj)

;; row index under point x,y or #f
(define (listbox-row-at obj x y)
  (let* ((h (listbox-row-h obj))
	 (off (listbox-scroll-offset obj))
	 (vis (or (listbox-visible-rows obj) (listbox-num-items obj)))
	 (row (+ off (quotient (- y (guiobj-y obj)) h))))
    (if (and (>= (- y (guiobj-y obj)) 0)
	     (< (- row off) vis)
	     (< row (listbox-num-items obj)))
	row
	#f)))

;; --- editing (editbox / combo behavior) ------------------------------------

(define (listbox-editing? obj) (eq? (guiobj-wstate obj) 'editing))

;; combo behavior while editing: the first item starting with the edit
;; text becomes the highlighted row (var1y), scrolled into view. Empty
;; text leaves the highlight where it is.
(define (listbox-prefix-match! obj)
  (let ((txt (guiobj-title obj)))
    (unless (string=? txt "")
      (let ((hit (let loop ((i 0) (t (guiobj-content obj)))
		   (cond
		    ((null? t) #f)
		    ((string-prefix? txt (car t)) i)
		    (else (loop (+ i 1) (cdr t)))))))
	(when hit
	  (guiobj-var1y-set! obj hit)
	  (listbox-scroll-to-row! obj hit))))
    (guiobj-changed-set! obj #t)
    obj))

(define (listbox-begin-edit! obj)
  (let ((txt (or (listbox-selected-item obj) "")))
    ;; selection moves to var1y while editing; title/value become
    ;; the edit text and cursor index (same convention as matrix)
    (guiobj-var1y-set! obj (guiobj-value obj))
    (guiobj-title-set! obj txt)
    (guiobj-value-set! obj (string-length txt)))
  (guiobj-wstate-set! obj 'editing)
  (set! *current-text-receiver* obj)
  (guiobj-changed-set! obj #t)
  (let ((action (guiobj-action obj)))
    (when action (action obj 'edit (guiobj-var1y obj))))
  obj)

(define (listbox-commit-edit! obj)
  (when (listbox-editing? obj)
    (let* ((txt (guiobj-title obj))
	   (items (guiobj-content obj))
	   (hit (let loop ((i 0))
		  (cond
		   ((>= i (length items)) #f)
		   ((string=? (list-ref items i) txt) i)
		   (else (loop (+ i 1)))))))
      (guiobj-wstate-set! obj 'normal)
      (guiobj-title-set! obj "")
      (guiobj-value-set! obj (or hit (guiobj-var1y obj) -1))
      (let ((action (guiobj-action obj)))
	(when action (action obj 'commit (guiobj-value obj))))))
  obj)

(define (listbox-cancel-edit! obj)
  (when (listbox-editing? obj)
    (guiobj-wstate-set! obj 'normal)
    (guiobj-title-set! obj "")
    (guiobj-value-set! obj (or (guiobj-var1y obj) -1)))
  obj)

(define (listbox-move-selection obj di)
  (let* ((n (listbox-num-items obj))
	 (cur (guiobj-value obj))
	 (ni (if (< cur 0)
		 (if (< di 0) (- n 1) 0)
		 (min (- n 1) (max 0 (+ cur di))))))
    (when (> n 0)
      (guiobj-value-set! obj ni)
      (listbox-scroll-to-row! obj ni)
      (guiobj-changed-set! obj #t)
      (let ((action (guiobj-action obj)))
	(when action (action obj 'select ni)))))
  obj)


;;======================================================================
;; selectlist: the IUP IupList DROPDOWN=YES flavor (single-select combo)
;;
;; IUP's IupList is a 4-in-1 element: plain list, dropdown combo
;; (DROPDOWN=YES), editbox combo (EDITBOX=YES), and multi-select list
;; (MULTIPLE=YES).  chui already covers the plain list (listbox) and
;; the editbox combo (listbox editbox: param); selectlist here covers
;; the DROPDOWN=YES flavor -- a compact face showing the selected item
;; plus a down arrow; clicking opens a popup list that floats OVER all
;; other widgets (drawn after the whole tree, hit-tested before it).
;; MULTIPLE=YES is not implemented.
;;
;; Behavior (matching IUP combo behavior):
;;   - click the face: open the popup (at most one open at a time)
;;   - click a popup row: select it, close, fire (action obj 'select idx)
;;   - click anywhere else: close; the click passes through to the
;;     widget underneath (IUP closes the dropdown on any outside click)
;;   - the popup opens below the face; if it would run past the bottom
;;     of the top-level it opens above instead
;; Mouse-only: no keyboard navigation of the popup (the closed face
;; needs none; use selectlist-select! programmatically).
;;======================================================================

(define *open-selectlist* #f)

(define (selectlist items #!key (params '()) (action #f) (drawproc #f)
		    (name #f) (visible-rows 8) (selected #f))
  (let ((p (alist-update 'visible-rows visible-rows params))
	(items (map ->string items)))
    (make-guiobj objtype: 'selectlist
		 title: ""
		 params: p
		 ;; IUP dropdowns always have a selection unless empty
		 value: (if (null? items) -1
			  (let ((i (or selected 0)))
			    (if (and (>= i 0) (< i (length items))) i 0)))
		 action: action
		 content: items
		 name: (or name (get-next-name 'sl))
		 drawproc: drawproc)))

;; --- state and model ------------------------------------------------------

(define (selectlist-items obj) (guiobj-content obj))

(define (selectlist-items-set! obj items)
  (guiobj-content-set! obj (map ->string items))
  (when (>= (guiobj-value obj) (length (guiobj-content obj)))
    (guiobj-value-set! obj -1))
  (guiobj-changed-set! obj #t)
  obj)

(define (selectlist-num-items obj) (length (guiobj-content obj)))

(define (selectlist-selected obj) (guiobj-value obj))

(define (selectlist-selected-item obj)
  (let ((i (guiobj-value obj)))
    (and (>= i 0) (< i (length (guiobj-content obj)))
	 (list-ref (guiobj-content obj) i))))

;; select programmatically: sets, closes any open popup, fires action
(define (selectlist-select! obj index)
  (let ((n (selectlist-num-items obj)))
    (guiobj-value-set! obj (if (and (>= index 0) (< index n)) index -1)))
  (selectlist-close! obj)
  (guiobj-changed-set! obj #t)
  (let ((action (guiobj-action obj)))
    (when action (action obj 'select (guiobj-value obj))))
  obj)

(define (selectlist-open? obj) (eq? (guiobj-wstate obj) 'open))

(define (selectlist-open! obj)
  (when (and *open-selectlist* (not (eq? *open-selectlist* obj)))
    (selectlist-close! *open-selectlist*))
  (set! *open-selectlist* obj)
  (guiobj-wstate-set! obj 'open)
  (guiobj-changed-set! obj #t)
  obj)

(define (selectlist-close! obj)
  (guiobj-wstate-set! obj 'normal)
  (when (eq? *open-selectlist* obj) (set! *open-selectlist* #f))
  (guiobj-changed-set! obj #t)
  obj)

;; --- geometry -------------------------------------------------------------

(define (selectlist-row-text-h obj)
  (call-with-values (lambda () (measure-text "Mg" (resolve-widget-font obj)))
    (lambda (w h) h)))

(define (selectlist-widest-item-w obj)
  (call-with-values
    (lambda ()
      (measure-text
	(let widest ((items (guiobj-content obj)) (w ""))
	  (if (null? items)
	      w
	      (widest (cdr items)
		      (if (> (string-length (car items))
			     (string-length w))
		  (car items) w))))
	(resolve-widget-font obj)))
    (lambda (tw th) tw)))

(define (selectlist-row-h obj)
  (or (get-param obj 'row-height)
      (+ 8 (selectlist-row-text-h obj))))

(define (selectlist-arrow-w obj) 20)

(define (selectlist-visible-rows obj)
  (or (get-param obj 'visible-rows) 8))

(define (selectlist-popup-h obj)
  (* (min (selectlist-visible-rows obj) (selectlist-num-items obj))
     (selectlist-row-h obj)))

;; popup rect: same x/width as the face, just below it; flips above
;; when it would run past the bottom of the top-level widget.  A
;; degenerate (0 0 0 0) rect for empty lists or unplaced widgets.
(define (selectlist-popup-rect obj)
  (let ((ph (selectlist-popup-h obj)))
    (if (or (<= ph 0)
	    (not (number? (guiobj-x obj)))
	    (not (number? (guiobj-y obj)))
	    (not (number? (guiobj-w obj))))
	(values 0 0 0 0)
	(let* ((x (guiobj-x obj))
	       (w (guiobj-w obj))
	       (y (+ (guiobj-y obj) (guiobj-h obj))))
	  (when (and *topwidget* (number? (guiobj-h *topwidget*))
		     (> (+ y ph) (guiobj-h *topwidget*)))
	    (set! y (- (guiobj-y obj) ph)))
	  (values x y w ph)))))

(define (point-in-selectlist-popup? obj x y)
  (call-with-values (lambda () (selectlist-popup-rect obj))
    (lambda (px py pw ph)
      (and (> ph 0) (xy-in-rect x y px py (+ px pw) (+ py ph))))))

;; item index at x,y inside the open popup, or #f
(define (selectlist-row-at obj x y)
  (call-with-values (lambda () (selectlist-popup-rect obj))
    (lambda (px py pw ph)
      (if (and (> ph 0) (xy-in-rect x y px py (+ px pw) (+ py ph)))
	  (let ((r (quotient (- y py) (selectlist-row-h obj))))
	    (if (< r (selectlist-num-items obj)) r #f))
	  #f))))

;; --- drawing --------------------------------------------------------------

;; the face: button-like, selected item left-aligned, down arrow right
(define (draw-selectlist obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (let* ((tm   (text-margin))
	 (font (resolve-widget-font obj))
	 (sel  (guiobj-value obj))
	 (t    (or (selectlist-selected-item obj) ""))
	 (tw   (call-with-values (lambda () (measure-text t font)) (lambda (w2 h2) w2)))
	 (th   (call-with-values (lambda () (measure-text "Mg" font)) (lambda (w2 h2) h2)))
	 (aw   (selectlist-arrow-w obj)))
    (draw-filled-rec x y w h (get-color ec))
    (draw-filled-rec (+ x et) (+ y et) (- w et et) (- h et et)
		     (if (selectlist-open? obj)
			 (style-color obj 'selection-color state 'hover-blue)
			 (get-color fc)))
    ;; text, clipped to the face minus the arrow strip
    (with-clip x y (- w aw) h
      (lambda ()
	(draw-str (+ x tm) (+ y (/ (- h th) 2)) t
		  (style-color obj 'fg-color state 'black) font)))
    ;; down arrow: stacked rects narrowing downward (8px tall),
    ;; centered on the face
    (let arrow-loop ((k 0) (half 4) (ay (+ y (/ h 2) -4)))
      (when (< k 4)
	(draw-filled-rec (inexact->exact (round (- (- (+ x w) (/ aw 2)) half)))
			 (inexact->exact (round ay))
			 (* half 2) 2
			 (style-color obj 'fg-color state 'black))
	(arrow-loop (+ k 1) (- half 1) (+ ay 2))))))

;; the open popup: drawn AFTER the whole tree (see show) so it floats
;; over every widget; deliberately NOT clipped
(define (draw-selectlist-popup obj)
  (call-with-values (lambda () (selectlist-popup-rect obj))
    (lambda (px py pw ph)
      (let* ((rh   (selectlist-row-h obj))
	     (tm   (text-margin))
	     (font (resolve-widget-font obj))
	     (sel  (guiobj-value obj))
	     (draw-rec (draw-rectangle-proc))
	     (draw-filled-rec (draw-filled-rectangle-proc))
	     (draw-str (make-font-aware-draw-str)))
	(draw-filled-rec px py pw ph (style-color obj 'bg-color 'active 'white))
	(when (and (number? sel) (>= sel 0)
		   (< sel (selectlist-visible-rows obj)))
	  (draw-filled-rec px (+ py (* sel rh)) pw rh
			   (style-color obj 'selection-color 'active 'hover-blue)))
	(let loop ((i 0) (tail (guiobj-content obj)))
	  (when (and (not (null? tail)) (< i (selectlist-visible-rows obj)))
	    (draw-str (+ px tm) (+ py (* i rh) tm) (car tail)
		      (style-color obj 'fg-color 'active 'black) font)
	    (loop (+ i 1) (cdr tail))))
	(draw-rec px py pw ph (get-color 'tab-shadow) 1)))))

;; backends/apps that manage their own refresh should call this after
;; drawing the tree; show() does it automatically at the root
(define (draw-open-popups)
  (when *open-selectlist* (draw-selectlist-popup *open-selectlist*)))



;; proc that takes x y w h color lt and draws a rectangle
(define draw-rectangle-proc (make-parameter print))

;; proc that takes x y w h color lt and draws a rectangle
(define draw-filled-rectangle-proc (make-parameter print))

;; proc that takes x y str color
(define draw-string-proc (make-parameter print))

;; proc that takes image x y w h
(define draw-image-proc (make-parameter #f))

;; tm - text margin
;; tw - text width
;; th - text height
;; align - center, left, right (for now)
;; (defstruct text-style
;;   x-offset
;;   y-offset)

;; x y w h - the rectangle
;; 
(define (text-in-rectangle-coords text tm tw th x y w h #!optional (align 'center))
  (let ((midpoint-x (+ x (/ w 2)))
	(midpoint-y (+ y (/ h 2))))
    (case align
      ((center)
       (values (to-int (- midpoint-x (/ tw 2))) ;; llx of text
		(to-int (+ y tm))))
      ((left)
       (values (to-int (+ x tm))(to-int (+ y tm))))
      ((right)
       (values (to-int (- x (+ tw tm)))
		(to-int (+ y tm))))
      (else (assert #f "alignment not one of center, left, right")
	    (values 0 0)))))

;;     http://www.cs.toronto.edu/~gfb/scheme/simple-macros.html
;;
;; Syntax for defining macros in a simple style similar to function definiton,
;;  when there is a single pattern for the argument list and there are no keywords.
;;
;; (define-simple-syntax (name arg ...) body ...)
;;

(define-syntax define-simple-syntax
  (syntax-rules ()
    ((_ (name arg ...) body ...)
     (define-syntax name (syntax-rules () ((name arg ...) (begin body ...)))))))

;; (define-syntax common:handle-exceptions
;;   (syntax-rules ()
;;     ((_ exn errstmt body ...)
;;      (begin body ...))))

;; Chrome colors (edge/face/shadow) reach draw procs as NAMES in the
;; color library (gdpwars custom draw procs rely on that contract).
;; Style overrides that are raw triples or sheet tokens get interned
;; into *colors* under a stable generated name so the contract holds.
(define *interned-colors* '())   ;; triple -> symbol
(define (intern-style-color triple)
  (let ((hit (assoc triple *interned-colors*)))
    (if hit
	(cdr hit)
	(let ((n (string->symbol
		  (conc "style-color-" (length *interned-colors*)))))
	  (set! *colors*
		(alist-update n
			      (apply (native-color-proc)
				     (normalize-color-triple triple))
			      *colors*))
	  (set! *interned-colors* (cons (cons triple n) *interned-colors*))
	  n))))
;; resolve a color spec (library symbol, style token, or (r g b)
;; triple) to a NATIVE color record, matching what style-color hands
;; to draw procs; #f passes through as #f
(define (resolve-color-spec spec fallback)
  (cond
   ((not spec) #f)
   ((symbol? spec)
    (let ((tok (resolve-color-token spec)))
      (if (and tok (>= (length tok) 3) (every number? (mx-take tok 3)))
	  (apply (native-color-proc) (normalize-color-triple tok))
	  (or (get-color spec)
	      (and fallback (get-color fallback))))))
   ((and (list? spec) (>= (length spec) 3) (every number? (mx-take spec 3)))
    (apply (native-color-proc) (normalize-color-triple spec)))
   (else (and fallback (get-color fallback)))))

;; frame: IUP-style group box. The border is drawn with a gap in the
;; top edge and the title is drawn into that gap, with its horizontal
;; midpoint coinciding with the frame boundary line. The interior is
;; transparent: children draw their own faces.
;;
(define (draw-frame obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (let* ((title (or (guiobj-title obj) ""))
	 (font  (resolve-widget-font obj))
	 (tm    (text-margin))
	 (tw    (call-with-values (lambda () (measure-text title font))
		     (lambda (tw th) tw)))
	 (th    (call-with-values (lambda () (measure-text "Mg" font))
		     (lambda (tw th) th)))
	 (col   (get-color ec)))
    (if (> tw 0)
	(let* ((pad   (* 2 tm))                   ;; corner inset before gap
	       (gap-0 (+ x pad))                  ;; gap start
	       (gap-1 (+ gap-0 tm tw tm)))        ;; gap end (tm padding on each side of text)
	  ;; border as five strips: top edge breaks around the title
	  (draw-filled-rec x y (- gap-0 x) et col)                    ;; top-left
	  (draw-filled-rec gap-1 y (- (+ x w) gap-1) et col)          ;; top-right
	  (draw-filled-rec x y et h col)                              ;; left
	  (draw-filled-rec (- (+ x w) et) y et h col)                 ;; right
	  (draw-filled-rec x (- (+ y h) et) w et col)                 ;; bottom
	  ;; title text drawn into the gap, vertically centered on the top boundary line
	  (draw-str (+ gap-0 tm) (+ y (quotient (- et th) 2))
		    title (style-color obj 'fg-color state 'black) font))
	(draw-rec x y w h col et))))

(define (chrome-color obj key state default-name)
  (let ((v (get-style obj key state #f)))
    (cond
     ((not v) default-name)
     ((symbol? v)
      (if (get-color v)
	  v
	  (let ((tok (resolve-color-token v)))
	    (if tok (intern-style-color tok) default-name))))
     ((and (list? v) (>= (length v) 3) (every number? (mx-take v 3)))
      (intern-style-color v))
     (else default-name))))

(define (with-guiobj obj state proc)
  (let* ((x  (guiobj-x obj))
	 (y  (guiobj-y obj))
	 (w   (guiobj-w obj))
	 (h   (guiobj-h obj))
	 (et  1)               ;; edge width
	 (muted    (guiobj-muted obj))
	 (draw-rec (draw-rectangle-proc))
	 (draw-filled-rec (draw-filled-rectangle-proc))
	 (draw-str (make-font-aware-draw-str))
	 (otype    (guiobj-objtype obj))
	 (state    (cond
		    ((eq? otype 'label) 'active) ;; labels don't react to mouse
		    (muted 'inactive)
		    (else state))))
(match (case state ;; edge face shadow, overridable via style/params
	     ((active)   '(tab-shadow light-gray  tab-highlight))
	     ((inactive) '(tab-shadow grey-0.7    tab-highlight))
	     ((hover)    '(tab-shadow hover-blue  tab-highlight))
	     ((clicked)  '(dark-grey black        grey-0.7))
	     (else       '(white     white       white)))
      ((ec fc sc) ;; edge color, face color, shadow color
       (let ((ec (chrome-color obj 'edge-color state
			       ;; tab edges need to be darker than the
			       ;; unselected face (grey-0.7) to be visible
			       (if (and (eq? otype 'button)
					(get-param obj 'tab))
				   'grey-0.3
				   ec)))
	     ;; a selected tab's face defaults to the window/content
	     ;; background so it reads as part of the pane; unselected
	     ;; tabs keep the state-table shade
	     (fc (chrome-color obj 'face-color state
			       (if (and (eq? otype 'button)
					(get-param obj 'tab)
					(not (eq? state 'inactive)))
				   'medium-grey
				   fc)))
	     (sc (chrome-color obj 'shadow-color state sc)))
	 (proc obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc))))))
      
(define (draw-canvas obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (if (draw-canvas-proc)
      ((draw-canvas-proc) obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
      (begin
        (draw-filled-rec x y w h (get-color 'light-grey))
        (draw-rec x y w h (get-color 'black) et)
        (draw-str (+ x 10) (+ y 10) "Canvas (no backend renderer)" (get-color 'black)))))

(define (draw-widget obj state)
  (case (guiobj-objtype obj)
    ((button label)(with-guiobj obj state draw-button-label))
    ((vslider)(with-guiobj obj state draw-vslider))
    ((hslider)(with-guiobj obj state draw-hslider))
    ((textbox)(with-guiobj obj state draw-textbox))
    ((checkbox radiobutton)(with-guiobj obj state draw-checkbox-radio))
    ((splitbox)(with-guiobj obj state draw-splitbox))
    ((canvas)(with-guiobj obj state draw-canvas))
    ((matrix)(with-guiobj obj state draw-matrix))
    ((listbox)(with-guiobj obj state draw-listbox))
    ((selectlist)(with-guiobj obj state draw-selectlist))
    ((frame)(with-guiobj obj state draw-frame))
    ((vbox hbox zbox tabs treenode radiogroup)) ;; these do not need drawing
    (else (print "ERROR: Invalid widget type " (guiobj-objtype obj)))))

;; ec - edge color, fc - face color, sc - shadow color
;; et - edge width (gives buttons a vaguely 3d look
;;
(define (draw-button-label obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (let ((image (or (and (eq? otype 'label) (guiobj-content obj))
		   ;; tree atlas tiles: texture handle parked in content slot
		   (and (get-param obj 'atlas-tile) (guiobj-content obj))))
	(draw-img (draw-image-proc)))
    (if (and image draw-img)
	(draw-img image x y w h)
	(let*-values
	    (((tm)   (text-margin))
	     ((t)    (guiobj-title obj))
	     ((font) (resolve-widget-font obj))
	     ((tw th)(measure-text t font))
	     ((tx ty)
	      (let ((align (or (get-param obj 'align) 'center)))
		(text-in-rectangle-coords t tm tw th x y w h align))))
	  ;; (print "draw "otype" for " (guiobj-name obj) " with title "t)
	  (if (eq? otype 'button)
	      (begin
		;; selected buttons (e.g. treenode selection) get a highlight
		;; face instead of the default button face
		(draw-filled-rec x y w h (get-color ec))
		;; a selected tab extends its face rect down over the
		;; bottom border so it merges into the content pane;
		;; all other buttons inset on all four sides
		(draw-filled-rec (+ x et)(+ y et)
				 (- w et et)
				 (if (and (get-param obj 'tab)
					  (not (eq? state 'inactive)))
				     (- h et)
				     (- h et et))
				 (if (get-param obj 'selected)
				     (style-color obj 'selection-color state 'hover-blue)
				     (get-color fc))))
	      (draw-filled-rec x y w h (if (get-style obj 'bg-color state)
					  (style-color obj 'bg-color state fc)
					  (get-color fc))))
	  (draw-str tx ty t (style-color obj 'fg-color state 'black) font)))))

(define (draw-vslider  obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (let* ((value    (min 1.0 (max 0.0 (or (guiobj-value obj) 0.0))))
	 (grip-h   (or (get-param obj 'grip-size) 20)) ;; grip size
	 (track-h  (max 0 (- h grip-h)))
	 (grip-lly (to-int (+ y (* value track-h)))))
    (draw-filled-rec x y w h (style-color obj 'bg-color state 'grey-0.1)) ;; the widget box
    (draw-rec x y w h (get-color ec) 1)
    (draw-filled-rec x grip-lly w grip-h (get-color fc))
    ))
	  
(define (draw-hslider  obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (let* ((value    (min 1.0 (max 0.0 (or (guiobj-value obj) 0.0))))
	 (grip-w   (or (get-param obj 'grip-size) 20)) ;; grip size
	 (track-w  (max 0 (- w grip-w)))
	 (grip-llx (to-int (+ x (* value track-w)))))
    (draw-filled-rec x y w h (style-color obj 'bg-color state 'grey-0.1)) ;; the widget box
    (draw-rec x y w h (get-color ec) 1)
    (draw-filled-rec grip-llx y grip-w h (get-color fc))
    ))
	  
;; ec - edge color, fc - face color, sc - shadow color
;; et - edge width (gives buttons a vaguely 3d look
;;
(define (draw-textbox obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (let*-values
      (((tm)   (text-margin))
       ((raw)  (guiobj-title obj))
       ;; password: param masks the display; the title keeps the real text
       ((t)    (if (get-param obj 'password)
		   (make-string (string-length raw) #\*)
		   raw))
       ((tl)   (string-length t))  ;; text length
       ((i)    (guiobj-value obj)) ;; the cursor index
       ((font) (resolve-widget-font obj))
       ;; lt=string left of cursor
       ((lt)   (if (> tl i)(substring t 0 i) t))
       ((cx th)(measure-text lt font))
       ((tw th)(measure-text t font))
       ((tx ty)
	(text-in-rectangle-coords t tm tw th x y w h 'left)))
    (draw-filled-rec x y w h (style-color obj 'bg-color state 'grey-0.9))
    (draw-str tx ty t (style-color obj 'fg-color state 'black) font)
    ;; now draw a rectangle for the cursor
    (if (eq? *current-text-receiver* obj) ;; I'm it.
	(draw-rec (+ x cx 2)(+ y 1) 2 (- h  2)(style-color obj 'fg-color state 'black) 1)
	;; tried to use content slot to flash the cursor - didn't work
#;	(if (guiobj-content obj)
	    (begin
	      (draw-rec (+ x cx 2)(+ y 1) 2 (- h  2)(get-color 'black) 1)
	      (guiobj-content-set! obj #f)
	      (guiobj-changed-set! obj #t))
	    (begin
	      (guiobj-content-set! obj #t)
	      (guiobj-changed-set! obj #t))))
    ))

;; listbox: bg, visible item rows, selection highlight, edit text
;; when editing (editbox mode). the auto vslider child draws itself.
(define (draw-listbox obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (let* ((rh (listbox-row-h obj))
	 (off (listbox-scroll-offset obj))
	 (vis (or (listbox-visible-rows obj) (listbox-num-items obj)))
	 (sel (if (listbox-editing? obj) (guiobj-var1y obj) (guiobj-value obj)))
	 (editing (listbox-editing? obj))
	 (tm (text-margin))
	 (font (resolve-widget-font obj)))
    ;; bg covers everything except the auto-slider strip: children
    ;; (the vslider) draw before the parent, so don't paint over it
    (draw-filled-rec x y (- w (listbox-slider-width obj)) h
		     (style-color obj 'bg-color state 'white))
    (when (and (number? sel) (>= sel 0)
	       (>= sel off) (< sel (+ off vis)))
      (draw-filled-rec x (+ y (* (- sel off) rh)) (- w (listbox-slider-width obj)) rh
		       (style-color obj 'selection-color state 'hover-blue)))
    (with-clip x y w h
      (lambda ()
	(let items-loop ((i off)
			 (tail (let drop ((k 0) (t (guiobj-content obj)))
				 (if (or (>= k off) (null? t)) t (drop (+ k 1) (cdr t))))))
	  (when (and (not (null? tail)) (< (- i off) vis))
	    (let ((cy (+ y (* (- i off) rh))))
	      (if (and editing (eq? i sel))
		  ;; editing row: draw the edit text + caret
		  (let* ((txt (guiobj-title obj))
			 (caret-x (+ x tm (call-with-values
					     (lambda ()
					       (measure-text
						(substring txt 0
						 (min (guiobj-value obj)
						      (string-length txt)))
						font))
					     (lambda (tw th) tw)))))
		    (draw-str (+ x tm) (+ cy tm) txt
			      (style-color obj 'fg-color state 'black) font)
		    (draw-rec caret-x (+ cy 1) 2 (- rh 2)
			      (style-color obj 'fg-color state 'black) 1))
		  (draw-str (+ x tm) (+ cy tm) (car tail)
			    (style-color obj 'fg-color state 'black) font)))
	    (items-loop (+ i 1) (cdr tail))))))
    (draw-rec x y w h (get-color 'tab-shadow) 1)))

;; splitbox draws only its sashes; the panes draw themselves.  show()
;; draws children before the parent, so sashes land on top.
(define (draw-splitbox obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (for-each
   (lambda (r)
     (draw-filled-rec (car r)(cadr r)(caddr r)(cadddr r)
		      (get-color (if (eq? state 'hover) 'hover-blue 'medium-grey))))
   (splitbox-sash-rects obj)))

;; ec - edge color, fc - face color, sc - shadow color
;; et - edge width (gives buttons a vaguely 3d look
;;
(define (draw-checkbox-radio obj x y w h et draw-rec draw-filled-rec draw-str otype state ec fc sc)
  (let*-values
      (((tm)    (text-margin))
       ((t)     (guiobj-title obj))
       ((font)  (resolve-widget-font obj))
       ((tw th) (measure-text t font))
       ((bs)    (checkable-box-size obj))
       ((bx by) (values x (+ y (quotient (- h bs) 2))))
       ((on)    (> (guiobj-value obj) 0)))
    (draw-filled-rec x y w h (if (get-style obj 'bg-color state)
				 (style-color obj 'bg-color state fc)
				 (get-color fc)))
    (draw-rec bx by bs bs (get-color ec) 1)
    (when on
      (if (eq? otype 'checkbox)
	  ;; filled square for checkbox
	  (draw-filled-rec (+ bx 2) (+ by 2) (- bs 4) (- bs 4) (get-color ec))
	  ;; inner square for radiobutton (concentric = round-ish look
	  ;; with rectangle-only backends)
	  (let ((in (quotient bs 3)))
	    (draw-filled-rec (+ bx in) (+ by in)
			     (- bs (* 2 in)) (- bs (* 2 in))
			     (get-color ec)))))
    (draw-str (+ bx bs tm) (+ y tm) t
	      (style-color obj 'fg-color state 'black) font)))

;; the indicator square size for checkbox/radiobutton: text height,
;; floored at 10px.  Layout and drawing must agree, so both call this.
(define (checkable-box-size obj)
  (call-with-values
      (lambda () (measure-text (guiobj-title obj) (resolve-widget-font obj)))
    (lambda (tw th) (max 10 th))))

;;======================================================================
;; splitbox — resizable split panes with a draggable sash
;;
;;   (splitbox left-pane right-pane)            vertical sash (default)
;;   (title! 'horizontal (splitbox top bot))    horizontal sash
;;   params: '((width . 600) (height . 400) (sash-size . 6))
;;
;; The value slot holds the sash position as a fraction (0..1) of the
;; track (total size minus the sashes).  Dragging the sash updates the
;; fraction and re-runs layout.  With more than two panes the first
;; pane takes the fraction and the rest share the remainder evenly.
;;======================================================================

;; NOTE: chicken's #!rest + #!key leaves the keyword pair in the rest
;; list, so params: is parsed out by hand.
(define (splitbox . args)
  (let*-values
      (((params children)
        (let loop ((head '()) (tail args))
          (if (null? tail)
              (values '() (reverse head))
              (if (eq? (car tail) 'params:)
                  (values (cadr tail)
                          (append (reverse head) (cddr tail)))
                  (loop (cons (car tail) head) (cdr tail)))))))
    (let ((obj (guiobj-with-children 'splitbox children)))
      (guiobj-params-set! obj params)
      (guiobj-value-set! obj 0.5)
      obj)))

(define (splitbox-sash-size obj) (or (get-param obj 'sash-size) 6))

;; 'vertical = vertical sash, panes side by side (IUP convention);
;; 'horizontal = horizontal sash, panes stacked.
(define (splitbox-orientation obj)
  (let ((p (get-param obj 'orientation)))
    (cond
     (p p)
     ((symbol? (guiobj-title obj)) (guiobj-title obj))
     (else 'vertical))))

(define (splitbox-fraction obj)
  (min 0.95 (max 0.05 (or (guiobj-value obj) 0.5))))

;; the sash rects for drawing and hit feedback: list of (x y w h)
(define (splitbox-sash-rects obj)
  (let* ((kids  (guiobj-children obj))
	 (sash  (splitbox-sash-size obj))
	 (horiz (eq? (splitbox-orientation obj) 'horizontal)))
    (let loop ((tail (cdr kids)) (prev (car kids)) (acc '()))
      (if (null? tail)
	  (reverse acc)
	  (let* ((nxt (car tail))
		 (r (if horiz
		       (list (- (guiobj-x nxt) sash) (guiobj-y obj)
			     sash (guiobj-h obj))
		       (list (- (guiobj-x nxt) sash) (guiobj-y nxt)
			     sash (guiobj-h nxt)))))
	    (loop (cdr tail) nxt (cons r acc)))))))

;; does x,y land on one of obj's sashes?
(define (point-on-sash? obj x y)
  (let loop ((rects (splitbox-sash-rects obj)))
    (if (null? rects)
	#f
	(let* ((r    (car rects))
	       (hit  (xy-in-rect x y (car r)(cadr r)
				 (+ (car r)(caddr r))
				 (+ (cadr r)(cadddr r)))))
	  (or hit (loop (cdr rects)))))))

;; sash-aware version of get-widget-at: prefer a splitbox whose sash
;; is under the point over the pane beside it
(define (get-widget-or-sash-at toplev x y)
  (let ((obj (get-widget-at toplev x y)))
    (let loop ((curr obj))
      (cond
       ((not curr) obj) ;; no splitbox ancestor: the widget itself
       ((and (eq? (guiobj-objtype curr) 'splitbox)
	     (point-on-sash? curr x y))
	curr)
       (else (loop (guiobj-parent curr)))))))

;; drag the sash of splitbox obj to mouse position x,y
(define (splitbox-drag! obj x y)
  (let* ((horiz (eq? (splitbox-orientation obj) 'horizontal))
	 (sash  (splitbox-sash-size obj))
	 (along (if horiz (guiobj-h obj) (guiobj-w obj)))
	 (track (- along (* sash (- (length (guiobj-children obj)) 1))))
	 (pos   (- (if horiz y x) (if horiz (guiobj-y obj) (guiobj-x obj)))))
    (when (> track 0)
      (guiobj-value-set! obj (min 0.95 (max 0.05 (/ pos track))))
      (update-coords (update-w-h obj) (guiobj-x obj) (guiobj-y obj))
      (add-widgets-for-redraw obj)
      (for-each (lambda (k) (guiobj-changed-set! k #t))
		(guiobj-children obj))
      (guiobj-changed-set! obj #t)))
  obj)

;;======================================================================
;; Canvas scroll offsets
;;
;;   A canvas opts into core-managed scrolling by carrying content-w
;;   and/or content-h params (content larger than the widget). The
;;   core keeps clamped scroll-x/scroll-y params (matrix's
;;   scroll-offset convention). The app's drawproc APPLIES the offset
;;   itself -- chui-cairo's with-camera is the natural way -- so the
;;   backend stays dumb.
;;
;;   Mouse wheel over the canvas scrolls it by wheel-step pixels per
;;   notch (default 40) when scrollable, and always delivers a
;;   'wheel event to the action -- (action obj x y 'none 'wheel delta)
;;   -- so apps that prefer zoom (ftfplan's scalefx/scalefy) can
;;   ignore the offset entirely.
;;======================================================================

(define (canvas-content-size obj)
  (values (or (get-param obj 'content-w) (guiobj-w obj))
          (or (get-param obj 'content-h) (guiobj-h obj))))

(define (canvas-scrollable? obj)
  (or (get-param obj 'content-w) (get-param obj 'content-h)))

(define (canvas-scroll-offset obj)
  (values (or (get-param obj 'scroll-x) 0)
          (or (get-param obj 'scroll-y) 0)))

(define (canvas-set-scroll-offset! obj sx sy)
  (call-with-values (lambda () (canvas-content-size obj))
    (lambda (cw ch)
      (set-param obj 'scroll-x
        (min (max 0 (- cw (guiobj-w obj))) (max 0 sx)))
      (set-param obj 'scroll-y
        (min (max 0 (- ch (guiobj-h obj))) (max 0 sy)))))
  (guiobj-changed-set! obj #t)
  obj)

(define (canvas-scroll-by! obj dx dy)
  (call-with-values (lambda () (canvas-scroll-offset obj))
    (lambda (sx sy)
      (canvas-set-scroll-offset! obj (+ sx dx) (+ sy dy)))))

;; wheel event on canvas obj at (x y); delta = notch count (+ = wheel up)
(define (canvas-wheel! obj x y delta)
  (when (and (canvas-scrollable? obj) (not (= delta 0)))
    (let ((step (or (get-param obj 'wheel-step) 40)))
      (canvas-scroll-by! obj 0 (* -1 delta step))))
  (let ((action (guiobj-action obj)))
    (when action
      (handle-exceptions ex #f
        (action obj x y 'none 'wheel delta))))
  (guiobj-changed-set! obj #t))

;; the default updater, returns #t if changes were made, #f otherwise
(define (make-widget-updater toplev)
  (let* ((lastobj #f)
	 (lastclicked #f))
    ;; mouse-button: 'right 'left 'middle 'none
    ;; mouse-mode:   'click 'drag 'move 'wheel 'none
    ;; wheel-delta:  notch count (+ = wheel up), only with mode 'wheel
    (lambda (mouse-button mouse-mode mouse-x mouse-y #!optional (wheel-delta 0))
      ;; an open selectlist popup floats above the tree: it gets the
      ;; click first; any other click closes it (and passes through)
      (let* ((popup (and *open-selectlist*
			 (point-in-selectlist-popup? *open-selectlist*
						     mouse-x mouse-y)
			 *open-selectlist*))
	     (just-closed (and *open-selectlist*
			       (not popup)
			       (equal? mouse-mode 'click)
			       (begin (selectlist-close! *open-selectlist*) #t)))
	     (obj (or popup (get-widget-or-sash-at toplev mouse-x mouse-y)))
	     (changed #f))
	(when (and lastobj (not obj))
	  (redraw lastobj 'active)
	  (set! changed #t)
	  (set! lastobj #f))
	(when lastclicked
	  (redraw lastclicked 'hover)
	  (set! lastobj lastclicked)
	  (set! lastclicked #f)
	  (set! changed #t))
	(set! *hovered-widget* (or lastclicked obj))
	(when obj
	  (cond
	   ((equal? mouse-mode 'wheel)
	    ;; wheel events go to canvas widgets only: other widgets
	    ;; would get arity surprises (button actions take 1 arg)
	    (when (eq? (guiobj-objtype obj) 'canvas)
	      (canvas-wheel! obj mouse-x mouse-y wheel-delta)
	      (set! changed #t)))
	   ((equal? mouse-mode 'drag) ;; for scrollbars
	    (redraw obj 'clicked)
	    (set! lastclicked obj)
	    (case (guiobj-objtype obj)
	      ((hslider) ;; update xpos in slider from mouse x and widget info
	       (let* ((w      (guiobj-w obj))
		      (x      (guiobj-x obj))
		      (offset (- mouse-x x))
		      (newval (if (and w (> w 0)) (min 1.0 (max 0.0 (/ offset (exact->inexact w)))) 0.5)))
		 (guiobj-value-set! obj newval)
		 (let ((action (guiobj-action obj)))
		   (when action
		     (handle-exceptions ex #f
		       (handle-exceptions ex2 (action obj)
			 (action obj mouse-x mouse-y mouse-button mouse-mode)))))
		 (guiobj-changed-set! obj #t)))
	      ((vslider) ;; update ypos in slider from mouse y and widget info
	       (let* ((h      (guiobj-h obj))
		      (y      (guiobj-y obj))
		      (offset (- mouse-y y))
		      (newval (if (and h (> h 0)) (min 1.0 (max 0.0 (/ offset (exact->inexact h)))) 0.5)))
		 (guiobj-value-set! obj newval)
		 (let ((action (guiobj-action obj)))
		   (when action
		     (handle-exceptions ex #f
		       (handle-exceptions ex2 (action obj)
			 (action obj mouse-x mouse-y mouse-button mouse-mode)))))
		 (guiobj-changed-set! obj #t)))
	      ((canvas)
	       (let ((action (guiobj-action obj)))
	      (if action
	      (begin
	      (action obj mouse-x mouse-y mouse-button mouse-mode)
	      (guiobj-changed-set! obj #t)))))
	      ((splitbox)
	       (splitbox-drag! obj mouse-x mouse-y)))
	      (set! changed #t))
	      ((equal? mouse-mode 'click) ;; left click
	    (redraw obj 'clicked)
	    (set! lastclicked obj)
	    (set! *current-text-receiver*
	   (if (eq? (guiobj-objtype obj) 'textbox)
	   obj
	   #f))
	    (case (guiobj-objtype obj)
	      ((hslider)
	       (let* ((w      (guiobj-w obj))
	   (x      (guiobj-x obj))
	   (offset (- mouse-x x))
	   (newval (if (and w (> w 0)) (min 1.0 (max 0.0 (/ offset (exact->inexact w)))) 0.5)))
	   (guiobj-value-set! obj newval)))
	      ((vslider)
	       (let* ((h      (guiobj-h obj))
	   (y      (guiobj-y obj))
	   (offset (- mouse-y y))
	   (newval (if (and h (> h 0)) (min 1.0 (max 0.0 (/ offset (exact->inexact h)))) 0.5)))
	   (guiobj-value-set! obj newval)))
      ((checkbox)
       (checkbox-toggle! obj))
      ((radiobutton)
       (let ((group (guiobj-parent obj)))
	 (if (eq? (guiobj-objtype group) 'radiogroup)
	     (begin
	       (radiogroup-select! group obj)
	       (let ((gaction (guiobj-action group)))
		 (when gaction (handle-exceptions ex #f (gaction group obj)))))
	     (checkbox-toggle! obj))))
      ((matrix)
	       ;; click a cell: select it; click the selected cell again: edit it
	       (call-with-values
	      (lambda () (matrix-cell-at obj mouse-x mouse-y))
	      (lambda (r c)
	      (when (number? r)
	      (let-values (((sr sc) (matrix-selected-cell obj)))
	   (if (and (eq? (guiobj-wstate obj) 'editing)
	   (eq? r sr) (eq? c sc))
	   #f ; already editing this cell, keep going
	   (begin
	   (when (matrix-editing? obj)
	   (matrix-commit-edit! obj))
	   (if (and (number? sr) (eq? r sr) (eq? c sc))
	   (matrix-begin-edit! obj r c)
	   (matrix-select-cell! obj r c)))))))))
      ((listbox)
       ;; click an item: select it; click the selected item
       ;; again with editbox: edit it
       (let ((r (listbox-row-at obj mouse-x mouse-y)))
	 (when (number? r)
	   (when (listbox-editing? obj) (listbox-commit-edit! obj))
	   (if (and (get-param obj 'editbox)
		    (eq? r (guiobj-value obj)))
	       (listbox-begin-edit! obj)
	       (listbox-select! obj r)))))
      ((selectlist)
       (cond
	(popup
	 ;; click inside the open popup: pick the row (gap below the
	 ;; last row: just close)
	 (let ((r (selectlist-row-at obj mouse-x mouse-y)))
	   (if (number? r)
	       (selectlist-select! obj r)
	       (selectlist-close! obj))))
	(just-closed #f) ;; the outside click already closed it
	(else (selectlist-open! obj))))
	      )
	    (let ((action (guiobj-action obj)))
	      (if (and action (not (eq? (guiobj-objtype obj) 'radiogroup)))
	    (case (guiobj-objtype obj)
	    ((button checkbox radiobutton)(action obj))
		    ((vslider hslider)
		     (handle-exceptions ex #f
		       (handle-exceptions ex2 (action obj)
			 (action obj mouse-x mouse-y mouse-button mouse-mode)))
		     (guiobj-changed-set! obj #t))
		    ((canvas)
		     (action obj mouse-x mouse-y mouse-button mouse-mode)
		     (guiobj-changed-set! obj #t))
		    )))
	    (set! changed #t))
	   ((and obj (not (equal? obj lastobj)))
	    (if lastobj (redraw lastobj 'active))
	    (redraw obj 'hover)
	    (set! lastobj obj)
	    (set! changed #t))))
	(values changed obj)))))

;;======================================================================
;; Timers
;;
;;   (add-timer! 1.0 refresh-runs)   ;; fire every second
;;
;; The backend event loop calls poll-timers! each iteration and uses
;; next-timer-delay to bound its event wait, so timers fire without
;; user input. A timer proc may mutate widgets and return #t to
;; request a full GUI refresh (the backend refreshes when poll-timers!
;; returns #t). Like the style-sheet watcher this replaces IUP's
;; iup:timer, but firing happens on the GUI thread - no background
;; thread, no interrupt-filter setup needed.
;;======================================================================

(define *timers* '())   ;; ((name interval-sec last-fire-ms proc) ...)

(define (add-timer! interval proc #!key (name #f))
  (let ((n (or name (get-next-name 'tm))))
    (remove-timer! n)
    (set! *timers* (append *timers* (list (list n interval (current-process-milliseconds) proc))))
    n))

(define (remove-timer! name)
  (set! *timers*
	(let loop ((ts *timers*) (acc '()))
	  (if (null? ts)
	      (reverse acc)
	      (loop (cdr ts)
		    (if (eq? (caar ts) name) acc (cons (car ts) acc)))))))

(define (clear-timers!) (set! *timers* '()))

(define (timer-names) (map car *timers*))

;; seconds until the earliest pending timer, or #f when no timers
(define (next-timer-delay)
  (let loop ((ts *timers*) (min-d #f))
    (if (null? ts)
	min-d
	(let* ((t (car ts))
	       (d (max 0 (/ (- (+ (* (cadr t) 1000) (caddr t))
			       (current-process-milliseconds))
			    1000))))
	  (loop (cdr ts) (if (or (not min-d) (< d min-d)) d min-d))))))

;; fire all due timers; returns #t if any fired proc asked for refresh
(define (poll-timers!)
  (let ((now (current-process-milliseconds)))
    (let loop ((ts *timers*) (refresh #f))
      (if (null? ts)
	  (if refresh #t #f)
	  (let ((t (car ts)))
	    (if (>= now (+ (* (cadr t) 1000) (caddr t)))
		(begin
		  (set-car! (cddr t) now)
		  (loop (cdr ts)
			(or refresh (handle-exceptions ex #f ((cadddr t))))))
		(loop (cdr ts) refresh)))))))

;;======================================================================
;; Children and content
;;======================================================================

(define (add-child obj child #!key (add-at #f))
  (let* ((children (guiobj-children obj)))
    (guiobj-parent-set! child obj)
    (guiobj-children-set! obj (append children (list child)))
    (request-layout! obj)
    obj))

(define (add-content obj child #!key (add-at #f))
  (let* ((content (or (guiobj-content obj) '())))
    (guiobj-parent-set! child obj)
    (guiobj-content-set! obj (append content (list child)))
    (request-layout! obj)
    obj))

;;======================================================================
;; Layout routines
;;======================================================================
;;
;; 1. is w,h already set? If so, use 'em
;; 2. is param 'width or 'height set? If so, use 'em
;; 3. get width/height of title text and add margin
;;
;; TODO: Create a text record, font+string
;;       and use the font in both display and
;;       size calculations
;;
;; TODO: Recalculate w and h if changed is set
;;
;; TODO: Set w and or h to -w or -h if expand
;;       param is set
;;
(define (set-width-height-per-title obj)
  (let* ((title (guiobj-title obj)) ;; get-text-width-height
	 (changed (guiobj-changed obj))
	 (image-path (get-param obj 'image))
	 (tile (get-param obj 'atlas-tile)))
    (cond
     ((and tile (atlas-tile-proc))
      (let-values (((w h) ((atlas-tile-proc) obj tile)))
	(guiobj-w-set! obj w)
	(guiobj-h-set! obj h)))
     ((and image-path (image-load-proc))
      (let-values (((w h) ((image-load-proc) obj image-path)))
	(guiobj-w-set! obj w)
	(guiobj-h-set! obj h)))
     (else
      (let*-values (((tw th)(measure-text title (resolve-widget-font obj)))
		    ((new-w) (or (and (not changed) (guiobj-w obj))
				 (get-param obj 'width)
				 (+ tw (* 2 (text-margin)))))
		    ((new-h) (or (and (not changed)(guiobj-h obj))
				 (get-param obj 'height)
				 (+ th (* 2 (text-margin))))))
	;; (print "title: "title", new-w: "new-w", new-h: "new-h", tw: "th, th: "th)
	(if new-w (guiobj-w-set! obj new-w))
	(if new-h (guiobj-h-set! obj new-h)))))))



;; for zbox, tabs etc. where there is content stored in
;; the content slot
;;
(define (rollup-width-height-by-content obj)
  (let* ((content (guiobj-content obj))
	 (fix     (if (null? content) ;; handle content with zero entries
		      0
		      #f))
	 (maxw    (or fix (apply max (map guiobj-w content))))
	 (maxh    (or fix (apply max (map guiobj-h content)))))
    (guiobj-w-set! obj maxw)
    (guiobj-h-set! obj maxh)
    obj))

(define (get-num-cols-rows obj)
  (let* ((num-children (length (guiobj-children obj)))
	 (num-cols     (or (get-param obj 'columns)
			   (inexact->exact (ceiling (sqrt num-children)))))
	 (num-rows     (or (get-param obj 'rows)
			   (ceiling (/ num-children num-cols)))))
    (values num-cols num-rows)))

(define (adj-children-w obj)
  (let ((w-targ (guiobj-w obj)))
    (for-each (lambda (child)
		(if (get-param child 'expandx)
		    (guiobj-w-set! child w-targ)))
	      (guiobj-children obj))))

(define (adj-children-h obj)
  (let ((h-targ (guiobj-h obj)))
    ;; (print "h-targ="h-targ)
    (for-each (lambda (child)
		(if (get-param child 'expandy)
		    (begin
		      ;; (print "setting "(guiobj-name child)" h to "h-targ)
		      (guiobj-h-set! child h-targ))))
	      (guiobj-children obj))))

;; NOTE: Gridbox will get the cols and rows and rewrite the hierarcy as
;;       a vbox holding hboxes


(define (set-fixed-width-height obj)
  (guiobj-w-set! obj (get-param obj 'width))
  (guiobj-h-set! obj (get-param obj 'height))
  obj)

;;     ;; adjust children height to max-h
;;     (for-each (lambda (child)
;; 		(let ((curr-h (guiobj-h child)))
;; 		  (unless (eq? curr-h max-h)
;; 		    (guiobj-h-set! child max-h)
;; 		    (guiobj-changed-set! child #t))))
;; 	      children)
;; 
;;     ;; add stuff as above by-col

    

(define (content-is-guiobj-list? obj)
  (and (member (guiobj-objtype obj) '(zbox tabs))
       (list? (guiobj-content obj))))

(define (content-is-guiobj? obj)
  (and (member (guiobj-objtype obj) '(scrollbox))
       (guiobj-content obj)))

;; paint gui to screen
;;
(define (show obj)
  ;; (print "show "(guiobj-name obj))
  (map show (guiobj-children obj))
  ;; (if (content-is-guiobj-list? obj)
  ;;     (map show (guiobj-content obj)))
  (let ((drawproc (or (guiobj-drawproc obj)
		      (default-draw-proc))))
    (if drawproc
	(drawproc obj (if (eq? obj *hovered-widget*) 'hover 'active))))
  ;; popups float above everything: draw once, after the root node
  ;; (the root draws last in this post-order walk)
  (when (and (not (guiobj-parent obj)) *open-selectlist*)
    (draw-open-popups)))

;; redraw one object given state
;;
(define (redraw obj state)
  (let ((drawproc (or (guiobj-drawproc obj)
		      (default-draw-proc) ;; usually draw-widget
		      )))
    (if drawproc (drawproc obj state))))

(define (re-place guiobj x y)
  (let ((res (update-coords
	      (update-w-h guiobj)
	      x y)))
    (clear-layout-dirty! guiobj)
    res))

(define (point-in-widget guiobj x y)
  (let* ((x0        (guiobj-x guiobj))
	 (y0        (guiobj-y guiobj))
	 (w         (guiobj-w guiobj))
	 (h         (guiobj-h guiobj)))
    (xy-in-rect x y x0 y0 (+ x0 w)(+ y0 h))))

;; find widget under coords
;;
(define (get-widget-at guiobj x y #!optional (result #f))
  ;; (print "looking at "(guiobj-name guiobj))
  (if (point-in-widget guiobj x y)
      (let loop ((children       (guiobj-children guiobj))
		 (matching-child #f))
	(if (null? children)
	    (or matching-child guiobj)
	    (let* ((child (car children)))
	      (loop (cdr children)
		    (or (get-widget-at child x y) matching-child)))))
      #f))

)
;; (define tl
;;   (update-coords
;;    (update-w-h
;;     (vbox
;;      (button "Pushme")
;;      (hbox (button "Exit")
;; 	   (button "Save"))))
;;    0 0))
;; 
;; (pp (guiobj->alists tl))
;; 
;; (print *last-nums*)


;; (import mattsgui)

