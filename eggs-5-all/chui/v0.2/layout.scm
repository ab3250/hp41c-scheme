

;; checkbox / radiobutton: indicator square + margin + title text
;;
(define (set-width-height-checkable obj)
  (let*-values
      (((title) (guiobj-title obj))
       ((changed) (guiobj-changed obj))
       ((tw th)  (measure-text title (resolve-widget-font obj)))
       ((bs)     (checkable-box-size obj))
       ((tm)     (text-margin))
       ((new-w)  (or (and (not changed) (guiobj-w obj))
		     (get-param obj 'width)
		     (+ bs tm tw (* 2 tm))))
       ((new-h)  (or (and (not changed) (guiobj-h obj))
		     (get-param obj 'height)
		     (max (+ th (* 2 tm)) (+ bs (* 2 tm))))))
    (if new-w (guiobj-w-set! obj new-w))
    (if new-h (guiobj-h-set! obj new-h))))

(define (set-width-height-by-row obj)
  (let* ((children (guiobj-children obj))
	 (override (if (null? children) 0 #f))
	 (curr-w   (guiobj-w obj))
	 (curr-h   (guiobj-h obj))
	 (tot-w    (or override (apply + (map guiobj-w children))))
	 (max-h    (or override (apply max (map guiobj-h children)))))
    (unless (eq? tot-w curr-w)
      (guiobj-w-set! obj tot-w)
      (guiobj-changed-set! obj #t))
    (unless (eq? max-h curr-h)
      (guiobj-h-set! obj max-h)
      (guiobj-changed-set! obj #t))))


;; frame inner padding: uniform margin on left/right/bottom; the top
;; reserves a line for the title that overlaps the border. Override
;; the margin with the frame's 'margin param.
;;
(define (frame-pad obj)
  (let* ((font (resolve-widget-font obj))
	 (th   (call-with-values (lambda () (measure-text "Mg" font))
		    (lambda (tw th) th)))
	 (m    (or (get-param obj 'margin) 6)))
    (values m (+ th m) m m)))

;; frame sizing: vbox rollup of the children, plus the padding.
;; width/height params override the outer size; expandx children
;; get the inner width.
;;
(define (frame-size obj)
  (call-with-values (lambda () (frame-pad obj))
    (lambda (pl pt pr pb)
      (let* ((children (guiobj-children obj))
	     (zero     (if (null? children) 0 #f))
	     (max-w    (or zero (apply max (map guiobj-w children))))
	     (tot-h    (or zero (apply + (map guiobj-h children))))
	     ;; the frame is never narrower than its title
	     (title-w  (call-with-values
			   (lambda ()
			     (measure-text (or (guiobj-title obj) "")
					   (resolve-widget-font obj)))
			   (lambda (tw th) (+ tw (* 4 (text-margin))))))
	     (new-w    (or (get-param obj 'width)
			   (max (+ max-w pl pr) title-w)))
	     (new-h    (or (get-param obj 'height) (+ tot-h pt pb)))
	     (inner-w  (- new-w pl pr)))
	(for-each (lambda (c)
		    (if (get-param c 'expandx)
			(guiobj-w-set! c inner-w)))
		  children)
	(unless (eq? (guiobj-w obj) new-w)
	  (guiobj-w-set! obj new-w)
	  (guiobj-changed-set! obj #t))
	(unless (eq? (guiobj-h obj) new-h)
	  (guiobj-h-set! obj new-h)
	  (guiobj-changed-set! obj #t)))))
  obj)


;; update coords given where parent says you should be px0 py0
;;
(define (update-coords obj px0 py0)
  (assert (and (number? px0)(number? py0)) "Parameters to update-coords not numbers")
  (guiobj-x-set! obj px0)
  (guiobj-y-set! obj py0)
  ;; (print "update-coords for "(guiobj-objtype obj)" "(guiobj-name obj)
  ;;	 " x,y="px0","py0" w,h="(guiobj-w obj)","(guiobj-h obj))
  (let* ((otype-orig (guiobj-objtype obj))
	 (otype      (if (eq? otype-orig 'tabs)
			 'vbox ;; NEED LOGIC HERE FOR 'left, 'right, 'top, 'bottom tabbed pane
			 otype-orig)))
  ;; now set up children
    (case otype
      ((vbox treenode scrollbox tabs radiogroup) ;; treenode behaves like a vbox
       (let loop ((children (guiobj-children obj))
		  (curr-y   py0)) ;; first child is at px0,py0
	 (when (not (null? children))
	   (let* ((child (car children))
		  (rem   (cdr children))
		  (child-h (guiobj-h child)))
	     ;; need a scissor box
	     (if (not child-h)
		 (print "ERROR: "(guiobj-objtype child)" missing h"))
	     (assert (number? child-h) "vbox, frame, treenode or scrollbox coord update but h not set")
	     (update-coords child px0 curr-y)
	     (loop rem (+ curr-y (guiobj-h child)))))
	 (if (eq? otype 'scrollbox)
	     (update-coords (guiobj-content obj) 0 0))))
      ((frame)
       ;; children inside the border, below the title line
       (call-with-values (lambda () (frame-pad obj))
	 (lambda (pl pt pr pb)
	   (let loop ((children (guiobj-children obj))
		      (curr-y   (+ py0 pt))) ;; first child at px0+pl, py0+pt
	     (when (not (null? children))
	       (let ((child (car children)))
		 (assert (number? (guiobj-h child)) "frame coord update but h not set")
		 (update-coords child (+ px0 pl) curr-y)
		 (loop (cdr children) (+ curr-y (guiobj-h child)))))))))
      ((hbox treebox) ;; treebox is effectively an hbox
       (let loop ((children (guiobj-children obj))
		  (curr-x   px0)) ;; first child is at px0,py0
	 (when (not (null? children))
	   (let* ((child (car children))
		  (rem   (cdr children))
		  (child-w (guiobj-w child)))
	     (assert (number? child-w) "hbox or treebox coord update but w not set")
	     (update-coords child curr-x py0)
	     (loop rem (+ curr-x child-w))))))
      ((zbox) 
       ;; strategy is to attempt to layout all panes visible
       ;; or not
       (for-each (lambda (pane)
		   (update-coords pane px0 py0))
		 (guiobj-content obj)))
      ((button label textbox canvas) #f) ;; no action needed
      ((matrix)
       ;; auto vslider child (virtual scrolling) sits at the right edge
       (when (matrix-has-slider? obj)
	 (let ((vs (car (guiobj-children obj))))
	   (update-coords vs
			  (- (+ px0 (guiobj-w obj)) (matrix-slider-width obj))
			  (+ py0 (matrix-titles-h obj))))))
      ((listbox)
       ;; auto vslider child (virtual scrolling) at the right edge,
       ;; full height
       (when (listbox-has-slider? obj)
	 (let ((vs (car (guiobj-children obj))))
	   (update-coords vs
			  (- (+ px0 (guiobj-w obj)) (listbox-slider-width obj))
			  py0))))
      ((checkbox radiobutton) #f)
      ((selectlist) #f) ;; leaf widget, positioned by its parent box
      ((vslider hslider) #f)
      ((splitbox)
       ;; children were sized by update-w-h; place them with sash
       ;; gaps between (the gap belongs to the splitbox, not a pane)
       (let* ((horiz (eq? (splitbox-orientation obj) 'horizontal))
	      (sash  (splitbox-sash-size obj)))
	 (let loop ((children (guiobj-children obj))
		    (curr-x   px0)
		    (curr-y   py0))
	   (unless (null? children)
	     (let ((child (car children)))
	       (update-coords child curr-x curr-y)
	       (if horiz
		   (loop (cdr children) curr-x
			 (+ curr-y (guiobj-h child) sash))
		   (loop (cdr children)
			 (+ curr-x (guiobj-w child) sash) curr-y)))))))
      ((clipbox)
       ;; calculate px0 and py0 from provided offsets
       (update-coords (car (guiobj-children obj)) px0 py0))
      (else
       (print "ERROR: update-coords for "(guiobj-objtype obj)" not implemented")
       (assert #f "update-coords missing implementation")))
    ;; ((gridbox)(set-width-height-by-col-row obj))
    ;; (else (print "ERROR: unhandled objtype "(guiobj-objtype obj)))
    obj))


;; recursively update the coords in widgets
;;
(define (update-w-h obj)
  (for-each update-w-h (guiobj-children obj))
  ;; TODO, make this a lambda and move into zbox etc below?
  (if (content-is-guiobj-list? obj)
      (for-each update-w-h (guiobj-content obj))
      (if (content-is-guiobj? obj)
	  (update-w-h (guiobj-content obj))))
  ;; (print "update-coords: "(guiobj->alist obj))
  (case (guiobj-objtype obj)
    ((button label textbox)
     ;; (print "objtype is " (guiobj-objtype obj))
     (set-width-height-per-title obj))
    ((checkbox radiobutton)
     (set-width-height-checkable obj))
    ((vbox radiogroup)
     (set-width-height-by-column obj)
     (adj-children-w obj))
    ((frame)
     (frame-size obj))
    ((hbox)
     (set-width-height-by-row    obj)
     (adj-children-h obj))
    ((zbox) ;; 
     (rollup-width-height-by-content obj))
     ;; future: get largest child and set w,h for all children to w,h
     ;; and then set zbox size to w,h
    ;; ((gridbox)(set-width-height-by-col-row obj))
    ((tabs)
     ;; figure out where the button are (left, right, top, bottom) and use
     ;; vbox or hbox logic accordingly
     (case 'top
       ((top bottom)
	(set-width-height-by-column obj)
	(adj-children-w obj))
       (else
	(set-width-height-by-row    obj)
	(adj-children-h obj))))
    ((vslider)
     (set-fixed-width-height obj))
    ((hslider)
     (set-fixed-width-height obj))
    ((matrix)
     ;; size to content unless width/height params override; with
     ;; visible-rows the height covers only the visible window and
     ;; the width includes the auto vslider
     (let* ((nc (matrix-num-cols obj))
	    (nr (matrix-num-rows obj))
	    (vis (or (matrix-visible-rows obj) nr))
	    (cw (matrix-cell-w obj))
	    (ch (matrix-cell-h obj))
	    (new-w (or (get-param obj 'width)
		       (+ (* nc cw) (matrix-slider-width obj))))
	    (new-h (or (get-param obj 'height)
		       (+ (matrix-titles-h obj) (* (min vis nr) ch)))))
       (guiobj-w-set! obj new-w)
       (guiobj-h-set! obj new-h)
       (when (matrix-has-slider? obj)
	 (let ((vs (car (guiobj-children obj))))
	   (guiobj-w-set! vs (matrix-slider-width obj))
	   (guiobj-h-set! vs (* (min vis nr) ch))))))
    ((selectlist)
     ;; face: widest item + arrow strip + padding; height one row
     (let ((new-w (or (get-param obj 'width)
		      (+ 16 (selectlist-arrow-w obj)
			 (selectlist-widest-item-w obj))))
	   (new-h (or (get-param obj 'height)
		      (+ 8 (selectlist-row-text-h obj)))))
       (guiobj-w-set! obj new-w)
       (guiobj-h-set! obj new-h)))
    ((listbox)
     ;; size to content unless width/height params override; with
     ;; visible-rows the height covers only the visible window and
     ;; the width includes the auto vslider
     (let* ((n (listbox-num-items obj))
	    (vis (or (listbox-visible-rows obj) n))
	    (rh (listbox-row-h obj))
	    (new-w (or (get-param obj 'width)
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
			   (lambda (tw th) (+ tw 16 (listbox-slider-width obj))))))
	    (new-h (or (get-param obj 'height)
		       (* (min vis n) rh))))
       (guiobj-w-set! obj new-w)
       (guiobj-h-set! obj new-h)
       (when (listbox-has-slider? obj)
	 (let ((vs (car (guiobj-children obj))))
	   (guiobj-w-set! vs (listbox-slider-width obj))
	   (guiobj-h-set! vs (* (min vis n) rh))))))
    ((scrollbox) ;;
     (populate-scrollbox obj)
     (let* ((child   (car (guiobj-children obj))) ;; top hbox
	    (content (guiobj-content obj)))
       (update-w-h child) 
       (update-w-h content)
       )
     ;; (adj-children-w obj)
     ;; (adj-children-h obj)
     ;;
     ;; populate-scrollbox uses fixed width, height to calculate and
     ;; set width and height on a vslider, an hslider and the content
     ;; vbox, then set the height and width on self directly.  we then
     ;; just call adj-children
     ;;
     ;; (vbox
     ;;  (hbox (vbox content) vslider)
     ;;  (hslider))
     ;;
     )
    ((clipbox canvas)
     (set-fixed-width-height obj))
    ((splitbox)
     (splitbox-size-children obj))
    ((treenode)
     (populate-treenode obj) ;; build the seen guiobjs for tree
     (for-each update-w-h (guiobj-children obj))
     (set-width-height-by-column obj)
     (adj-children-w obj))
    #;((treebox)
     (populate-treebox obj)
     (set-width-height-by-row obj)
     (adj-children-h obj))
    (else (print "ERROR: unhandled objtype "(guiobj-objtype obj))))
  obj)


;; 
;; splitbox sizing: the box takes width/height params if given, else
;; rolls up from the children (sum along the split axis + sashes, max
;; across).  Then the panes are sized: first pane gets the value-slot
;; fraction of the track (total minus sashes), the rest share the
;; remainder evenly; every pane gets the full cross-axis size.
;;
(define (splitbox-size-children obj)
  (let* ((kids  (guiobj-children obj))
	 (n     (length kids))
	 (sash  (splitbox-sash-size obj))
	 (horiz (eq? (splitbox-orientation obj) 'horizontal)))
    (when (> n 0)
      (let* ((along (if horiz (map guiobj-h kids) (map guiobj-w kids)))
	     (cross (if horiz (map guiobj-w kids) (map guiobj-h kids)))
	     (own-along
	      (or (get-param obj (if horiz 'height 'width))
	     (if horiz (guiobj-h obj) (guiobj-w obj))
	     (+ (apply + along) (* sash (- n 1)))))
	     (own-cross
	      (or (get-param obj (if horiz 'width 'height))
	     (if horiz (guiobj-w obj) (guiobj-h obj))
	     (apply max cross))))
	(if horiz
	    (begin
	      (guiobj-h-set! obj own-along)
	      (guiobj-w-set! obj own-cross))
	    (begin
	      (guiobj-w-set! obj own-along)
	      (guiobj-h-set! obj own-cross)))
	(let* ((track (- own-along (* sash (- n 1))))
	       (first (to-int (* (splitbox-fraction obj) track)))
	       (rest  (if (> n 1)
			 (to-int (/ (- track first) (- n 1)))
			 0)))
	  (let loop ((i 0) (tail kids))
	    (unless (null? tail)
	      (let ((child (car tail)))
		(if horiz
		    (begin
		      (guiobj-h-set! child (if (= i 0) first rest))
		      (guiobj-w-set! child own-cross))
		    (begin
		      (guiobj-w-set! child (if (= i 0) first rest))
		      (guiobj-h-set! child own-cross)))
		(loop (+ i 1) (cdr tail)))))))))
  obj)

(define (set-width-height-by-column obj)
  (let* ((children (guiobj-children obj))
	 (override (if (null? children) 0 #f)) ;; no children? set w and h to 0
	 (curr-w   (guiobj-w obj))
	 (curr-h   (guiobj-h obj))
	 (max-w    (or override (apply max (map guiobj-w children))))
	 (tot-h    (or override (apply + (map guiobj-h children)))))
    (unless (eq? curr-w max-w)
      (guiobj-w-set! obj max-w)
      (guiobj-changed-set! obj #t))
    (unless (eq? curr-h tot-h)
      (guiobj-h-set! obj tot-h)
      (guiobj-changed-set! obj #t))))
