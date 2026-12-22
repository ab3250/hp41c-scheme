;; (module widgets
;;   *
;;   
;; (import scheme
;; 	chicken.base
;; 	matchable
;; 	typed-records)

;;======================================================================
;; The widgets
;;======================================================================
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

(define (label title #!key (params '())(name #f))
  (let ((obj (make-guiobj objtype: 'label title: title
			    params: params
			    resources: '()))) ;; Anchor resources here
    (guiobj-name-set! obj (or name (get-next-name 'l)))
    obj))

(define (button title #!key (params '())(action #f)(drawproc #f)
		(name #f))
  (make-guiobj objtype: 'button title: title
	       params: params
	       action: action
	       name: (or name (get-next-name 'b))
	       drawproc: drawproc
	       resources: '())) ;; Anchor resources here

(define (guiobj-with-children objtype children #!key (name #f)(title #f))
  (let* ((myobj (make-guiobj objtype: objtype
			     children: children
			     name: (or name (get-next-name objtype))
			     resources: '()))) ;; Anchor resources here
    ;; (if name  (guiobj-name-set! myobj name))
    (if title (guiobj-title-set! myobj title))
    (for-each (lambda (child)
		;; (print (guiobj-name child) " added to " (guiobj-name myobj))
		(guiobj-children-set! myobj (append (guiobj-children myobj) (list child))))
	      children)
    myobj))

(define (make-guiobj-with-resources objtype children #!key (name #f)(title #f)(resources '()))
  (let* ((myobj (make-guiobj objtype: objtype
			     children: children
			     name: (or name (get-next-name objtype))
			     resources: resources)))
    (if title (guiobj-title-set! myobj title))
    (for-each (lambda (child)
		(guiobj-children-set! myobj (append (guiobj-children myobj) (list child))))
	      children)
    myobj))

(define (make-guiobj-with-resources-and-finalizer objtype children #!key (name #f)(title #f)(resources '())(finalizer #f))
  (let* ((myobj (make-guiobj objtype: objtype
			     children: children
			     name: (or name (get-next-name objtype))
			     resources: resources)))
    (if title (guiobj-title-set! myobj title))
    (for-each (lambda (child)
		(guiobj-children-set! myobj (append (guiobj-children myobj) (list child))))
	      children)
    ;; Anchor finalizer to the widget object to ensure native cleanup
    (when finalizer
      (set-finalizer! myobj finalizer))
    myobj))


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

(define (slider #!key (params '())(name #f)(title #f)(action #f)(drawproc #f))
  (make-guiobj objtype: 'slider title: title
	       params: params
	       action: action
	       name: (or name (get-next-name 's))
	       drawproc: drawproc
	       resources: '())) ;; Anchor resources here

(define (textbox title #!key (params '())(name #f)(drawproc #f))
  (make-guiobj objtype: 'textbox title: title
	       params: params
	       name: (or name (get-next-name 't))
	       drawproc: drawproc
	       resources: '())) ;; Anchor resources here


(define (canvas draw-fn #!key (width 300) (height 200) (params '()) (action #f) (drawproc #f) (name #f))
  (let ((p (alist-update 'width width (alist-update 'height height params))))
    (make-guiobj objtype: 'canvas
                 title: "canvas"
                 params: p
                 action: action
                 content: draw-fn
                 name: (or name (get-next-name 'ca))
                 drawproc: drawproc
                 w: width
                 h: height
                 resources: '())))

(define (vslider #!key (width #f) (height #f)
		 (params '())
		 (action #f) (drawproc #f)
		 (name #f)   (value 0.5))
  (let* ((w (or width (alist-ref 'width params) *default-slider-width*))
	 (h (or height (alist-ref 'height params) *default-slider-height*))
	 (p (alist-update 'width w
			  (alist-update 'height h
					(alist-update 'expandy (if height #f #t) params)))))
    (make-guiobj objtype: 'vslider
		 value: value
		 params: p
		 action: action
		 name: (or name (get-next-name 'vs))
		 drawproc: drawproc
		 w: w
		 h: h)))

;; tabs guiobj
;;    vbox|hbox button1 button2 ...
;;    zbox
;;
(define (tabs . children)
  ;; (guiobj-with-children 'tabs children))
  (let ((obj (make-guiobj objtype: 'tabs
			  name: (get-next-name 'tabs))))
    (guiobj-children-set! obj (list
			       (hbox) ;; the buttons, 'left or 'right, use vbox
			       (zbox)))
    (for-each
     (lambda (tab)
       (let ((name (car tab))
	     (content (cadr tab)))
	 ;; (print "Adding tab "name", content "content)
	 (add-tab obj name content)))
     children)
    (if (not (null? children))(set-tab obj (caar children)))
    obj))

;; add at end or add-at Nth location
;;
;;     (tabs ;; similar to vbox or hbox
;;        (hbox (button "tab1") ... ) ;; vbox if tabs on left
;;        (zbox (content1 ...)))
;;
(define (add-tab obj tabname tabcontent #!key (add-at #f))
  ;; add a button to the tab-buttons (first hbox) and
  ;; add content to the tab-contents (second vbox)
  (let* ((children     (guiobj-children obj))
	 (tab-buttons  (car children))    ;; hbox or vbox
	 (tab-zbox     (cadr children))  ;; zbox
	 (new-button   (button tabname
			       params: '((tab . #t))
			       action: (lambda (o)
					 (set-tab obj tabname)))))
    (add-child tab-buttons new-button)
    (zbox-add tab-zbox tabcontent)))

;; set tab to active
;;
(define (set-tab obj tabname)
  (let* ((children    (guiobj-children obj))
	 (tab-vbox    (car children))
	 (tab-buttons (guiobj-children tab-vbox))
	 (tab-zbox    (cadr children)) ;; zbox
	 (tab-panes   (guiobj-content tab-zbox))
	 (tab-labels  (map guiobj-title tab-buttons))
	 (tab-num     (list-index (lambda (x)(equal? x tabname))
				  tab-labels)))
    ;; set all to dimmed
    (for-each (lambda (o)
		(guiobj-muted-set! o #t))
	      tab-buttons)
    (when tab-num
      (guiobj-muted-set! (list-ref tab-buttons tab-num) #f)
      (let* ((thetab (list-ref tab-panes tab-num)))
	(guiobj-children-set! tab-zbox (list thetab))
	;; TODO: need to figure out best way to do efficient refresh
	(guiobj-changed-set! thetab #t)
	;; (add-widgets-for-redraw tab-zbox thetab)
	(show tab-zbox) ;; this fixes tabs needing redraw but the refresh/redraw approach needs refining
	(show tab-vbox) ;; redraw the buttons
	(request-layout! obj)
	))
    obj))

;; treenode
;; Tree look: when the backend provides an atlas-tile-proc (see
;; tools/gen-tree-atlas.scm for the tile layout), each visible node
;; becomes one flat row:
;;
;;   (hbox ancestor-guide-tiles... own-tile node-button)
;;
;; The own-tile carries the elbow/tee connector plus a triangle
;; (branches) or dot (leaf); guide tiles draw the vertical lines that
;; keep ancestor columns connected, IUP/Explorer style.  Without an
;; atlas backend we fall back to the old "v"/">" text toggles.
(define (tree-tile-guiobj tile-index #!key (action #f))
  (let ((params (list (cons 'atlas-tile tile-index) '(expandy . #t))))
    (if action
        (button "" params: params action: action)
        (label "" params: params))))

(define (populate-treenode-flat obj)
  (let* ((content  (or (guiobj-content obj) '()))
         (selected (get-param obj 'selected-node)))
    (guiobj-children-set! obj '())
    (let add-rows ((items content) (guides '()))
      (unless (null? items)
        (let* ((item          (car items))
               (last?         (null? (cdr items)))
               (node-name     (or (guiobj-title item) ""))
               (has-children? (and (guiobj-content item)
                                   (not (null? (guiobj-content item)))))
               (expanded?     (not (eq? (guiobj-wstate item) 'collapsed)))
               (toggle-action (lambda (b)
                                (guiobj-wstate-set! item (if expanded? 'collapsed 'expanded))
                                (guiobj-changed-set! item #t)
                                (guiobj-changed-set! obj #t)
                                (request-layout! obj)))
               (select-action (lambda (b) (tree-select-node! obj item)))
               (node-action   (lambda (b)
                                (cond
                                 ((guiobj-action item) ((guiobj-action item) item))
                                 ((guiobj-action obj)  ((guiobj-action obj) item))
                                 (has-children?        (toggle-action b))
                                 (else #f))))
               (node-btn      (button (string-append " " node-name " ")
                                      action: (if (get-param obj 'selection-cb)
                                                  select-action
                                                  node-action)))
               ;; tile indices match tools/gen-tree-atlas.scm
               (own-tile      (cond
                               ((and has-children? expanded?) (if last? 4 6))
                               (has-children?                 (if last? 5 7))
                               (else                          (if last? 8 9))))
               (own-col       (if (memq own-tile '(4 5 6 7))
                                  (tree-tile-guiobj own-tile action: toggle-action)
                                  (tree-tile-guiobj own-tile)))
               (row           (apply hbox
                                     (append
                                      (map (lambda (g)
                                             (tree-tile-guiobj (if (eq? g 'v) 1 0)))
                                           guides)
                                      (list own-col node-btn)))))
          (when (eq? item selected) (set-param node-btn 'selected #t))
          (set-param item 'node-btn node-btn)
          (add-child obj row)
          (when (and has-children? expanded?)
            (add-rows (guiobj-content item)
                      (append guides (list (if last? 'blank 'v))))))
        (add-rows (cdr items) guides))
      obj)))

(define (populate-treenode obj #!key (depth 0))
  (if (atlas-tile-proc)
      (populate-treenode-flat obj)
      (let* ((content (or (guiobj-content obj) '()))
	 (selected (get-param obj 'selected-node)))
    (guiobj-children-set! obj '())
    (for-each
     (lambda (item)
       (let* ((node-name     (or (guiobj-title item) ""))
	      (has-children? (and (guiobj-content item) (not (null? (guiobj-content item)))))
	      (expanded?     (not (eq? (guiobj-wstate item) 'collapsed)))
	      (toggle-action (lambda (b)
			       (guiobj-wstate-set! item (if expanded? 'collapsed 'expanded))
			       (guiobj-changed-set! item #t)
			       (guiobj-changed-set! obj #t)))
	      (toggle-btn    (if has-children?
				 (button (if expanded? "v" ">") action: toggle-action)
				 (label "   ")))
	      (select-action (lambda (b)
			       (tree-select-node! obj item)))
	      (node-action   (lambda (b)
			       (cond
				((guiobj-action item)
				 ((guiobj-action item) item))
				((guiobj-action obj)
				 ((guiobj-action obj) item))
				(has-children?
				 (toggle-action b))
				(else #f))))
	      (node-btn      (button (string-append " " node-name " ")
				    action: (if (get-param obj 'selection-cb)
						select-action
						node-action)))
	      (hdr           (hbox toggle-btn node-btn)))
	 (when (eq? item selected)
	   (set-param node-btn 'selected #t))
	 (set-param item 'node-btn node-btn)
	 (if (and has-children? expanded?)
	     (add-child obj (vbox hdr (hbox (label "  ") item)))
	     (add-child obj hdr))))
	 content)
	 obj)))


(define (hslider #!key (width #f) (height #f)
		 (params '())
		 (action #f) (drawproc #f)
		 (name #f)   (value 0.5))
  (let* ((w (or width (alist-ref 'width params) 200))
	 (h (or height (alist-ref 'height params) 15))
	 (p (alist-update 'width w
			  (alist-update 'height h
					(alist-update 'expandx (if width #f #t) params)))))
    (make-guiobj objtype: 'hslider
		 value: value
		 params: p
		 action: action
		 name: (or name (get-next-name 'hs))
		 drawproc: drawproc
		 w: w
		 h: h)))


(define (treenode title #!key
		  (initpath #f)
		  (params '())
		  (action #f)
		  (selection-cb #f)
		  (name #f)
		  (drawproc #f)
		  (value #f))
  (let ((tn (make-guiobj objtype: 'treenode
			 title: title
			 content: '()
			 children: '()
			 params: (if selection-cb
				     (alist-update 'selection-cb selection-cb params)
				     params)
			 action: action
			 value: value
			 wstate: 'expanded
			 name: (or name (get-next-name 't))
			 drawproc: drawproc)))
    (when initpath
      (if (and (pair? initpath) (pair? (car initpath)))
	  (for-each (lambda (p) (tree-add-node tn p)) initpath)
	  (tree-add-node tn initpath)))
    tn))

;; (tree-add-node obj '("the" "path" "goes" "here"))
;; nodes are added to the content slot list
;; and the children are created by a call to populate-treenode.
;; As nodes are folded or unfolded the children are
;; rebuilt, also with populate-treenode
;;
(define (tree-add-node obj path #!key (action #f) (value #f))
  (if (and path (not (null? path)))
      (let* ((node-name (if (pair? path) (car path) path))
	     (rem       (if (pair? path) (cdr path) '()))
	     (node      (or (get-content-by-title obj node-name)
			    (let ((new-node (treenode node-name)))
			      (add-content obj new-node)
			      (guiobj-parent-set! new-node obj) ;; so we can walk the tree
			      new-node))))
	(if (not (null? rem))
	    (tree-add-node node rem action: action value: value)
	    (begin
	      (if action (guiobj-action-set! node action))
	      (if value  (guiobj-value-set! node value))
	      node)))
      obj))

(define (tree-find-node obj path)
  (if (or (not path) (null? path))
      obj
      (let* ((node-name (if (pair? path) (car path) path))
	     (rem       (if (pair? path) (cdr path) '()))
	     (child     (get-content-by-title obj node-name)))
	(if child
	    (if (null? rem) child (tree-find-node child rem))
	    #f))))

;; --- selection -------------------------------------------------------------
;;
;; A treenode with a 'selection-cb param routes node clicks through
;; tree-select-node!: the node is remembered in param 'selected-node,
;; its button gets param 'selected (drawn highlighted), and the
;; callback fires as (cb tree node).

(define (tree-selected-node obj) (get-param obj 'selected-node))

(define (tree-select-node! obj node)
  (let ((cb (get-param obj 'selection-cb))
	(old (get-param obj 'selected-node)))
    (unless (eq? node old)
      (when old
	(let ((ob (get-param old 'node-btn)))
	  (when ob
	    (set-param ob 'selected #f)
	    (add-widgets-for-redraw ob))))
      (set-param obj 'selected-node node)
      (let ((nb (get-param node 'node-btn)))
	(when nb
	  (set-param nb 'selected #t)
	  (add-widgets-for-redraw nb)))
      (when cb (handle-exceptions ex #f (cb obj node)))))
  obj)

;; --- dynamic rebuild (megatest runs tree is rebuilt constantly) -----------

(define (tree-clear! obj)
  (guiobj-content-set! obj '())
  (guiobj-children-set! obj '())
  (set-param obj 'selected-node #f)
  (guiobj-changed-set! obj #t)
  (request-layout! obj)
  obj)

;; remove a node (by path or node object) from its parent's content.
;; NOTE: do not trust guiobj-parent here - after re-place/populate the
;; node objects get re-parented into internal layout boxes, so the
;; content-list parent is found by walking down from obj.
(define (tree-remove-node! obj path-or-node)
  (let ((node (if (pair? path-or-node)
		  (tree-find-node obj path-or-node)
		  path-or-node)))
    (when node
      (let find ((cur obj))
	(let ((cs (or (guiobj-content cur) '())))
	  (if (memq node cs)
	      (begin
		(guiobj-content-set! cur (filter (lambda (c) (not (eq? c node))) cs))
		(when (eq? (get-param cur 'selected-node) node)
		  (set-param cur 'selected-node #f))
		(guiobj-changed-set! cur #t)
		(request-layout! cur))
	      (for-each find cs)))))
    obj))

;; expand every node in the tree (rebuild happens on the next layout)
(define (tree-expand-all! obj #!key (collapse #f))
  (let walk ((n obj))
    (guiobj-wstate-set! n (if collapse 'collapsed 'expanded))
    (for-each walk (or (guiobj-content n) '())))
  (guiobj-changed-set! obj #t)
  (request-layout! obj)
  obj)
