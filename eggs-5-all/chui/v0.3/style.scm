;; style.scm — CSS-like style sheets for chui (see PLAN_STYLES.md)
;;
;; Sheet syntax (s-expressions):
;;
;;   (style-sheet
;;     (define-color hover-blue (100 150 255))
;;     (define-font  body "UbuntuSans.ttf" :size 16)
;;     (rule * (font body) (fg-color black))
;;     (rule button (bg-color tab-highlight) (font body :size 14))
;;     (rule /main-panel/save-btn (fg-color white))
;;     (rule /main-panel button (font mono))
;;     (rule button (state hover (bg-color hover-blue)))
;;     (rule /toolbar (inherit #f) (bg-color dark-grey)))
;;
;; Selectors:
;;   *                 everything
;;   button            any widget whose name or objtype is `button`
;;   /a/b/c            exact path from root; segments match name or objtype
;;   /a/b button       `button` anywhere under path /a/b
;;
;; Cascade per widget: inherited < * rules < type rules < path rules;
;; later rules of equal specificity win.  Inline params still beat
;; everything (see get-style).  (inherit #f) stops propagation into a
;; subtree: children of that widget start from an empty style.
;;
;; Call order: (load-style-sheet "theme.sexpr") then (apply-styles
;; toplev) before run-gui, or any time followed by refresh-gui.

;; --- sheet state ----------------------------------------------------

(define *style-sheet* '())          ;; parsed rules: (prefix final props)
(define *style-color-tokens* '())   ;; name -> (r g b)
(define *style-font-tokens* '())    ;; name -> font-record

(define (read-all-sexprs port)
  (let loop ((acc '()))
    (let ((x (read port)))
      (if (eof-object? x) (reverse acc) (loop (cons x acc))))))

;; |a/b| => (a b)
(define (split-path-sym sym)
  (map string->symbol
       (filter (lambda (s) (not (equal? s "")))
               (string-split (symbol->string sym) "/"))))

;; --- value parsing ---------------------------------------------------

(define (parse-color-value v)
  (cond
   ((symbol? v) v)                          ;; library name or token
   ((and (list? v) (>= (length v) 3)
	 (every number? (mx-take v 3))) v)  ;; rgb triple
   (else (error "style-sheet: bad color value" v))))

;; scan a flat (kw val kw val ...) tail for kw
(define (kw-ref kw lst)
  (let loop ((l lst))
    (cond
     ((null? l) #f)
     ((eq? (car l) kw) (and (pair? (cdr l)) (cadr l)))
     (else (loop (cdr l))))))

(define (parse-font-value args)
  (let ((base (car args))
	(size (kw-ref ':size (cdr args))))
    (cond
     ((symbol? base)
      (let ((tok (alist-ref base *style-font-tokens*)))
	(if tok
	    (make-font-record path: (font-record-path tok)
			      size: (or size (font-record-size tok)))
	    (error "style-sheet: unknown font token" base))))
     ((string? base) (make-font-record path: base size: (or size 16)))
     (else (error "style-sheet: bad font value" base)))))

;; one property => list of (key . value) pairs
;; (state <st> (k v)...) produces ((st k) . v) pairs
(define (parse-prop p)
  (cond
   ((not (pair? p)) (error "style-sheet: bad property" p))
   ((eq? (car p) 'state)
    (let ((st (cadr p)))
      (apply append
	     (map (lambda (sp)
		    (if (and (pair? sp) (symbol? (car sp)) (= 2 (length sp)))
			(list (cons (list st (car sp)) (parse-value (cadr sp))))
			(error "style-sheet: bad state property" sp)))
		  (cddr p)))))
   ((eq? (car p) 'inherit) (list (cons 'inherit (cadr p))))
   ((eq? (car p) 'font)    (list (cons 'font (parse-font-value (cdr p)))))
   ((symbol? (car p))      (list (cons (car p) (parse-value (cadr p)))))
   (else (error "style-sheet: bad property" p))))

(define (parse-value v)
  (if (and (list? v) (>= (length v) 3) (every number? (mx-take v 3)))
      v
      v))  ;; symbols pass through; triples pass through

;; --- selector parsing -------------------------------------------------
;; returns (values prefix final exact); exact = path-only selector
;; (prefix must be the immediate ancestor chain), vs path+type where
;; the prefix may be any ancestor chain.

(define (parse-selector toks)
  (let ((first (car toks)))
    (cond
     ((eq? first '*) (values '() '* #f))
     ((symbol? first)
      (if (memq #\/ (string->list (symbol->string first)))
	  (let ((segs (split-path-sym first)))
	    (if (and (pair? (cdr toks)) (symbol? (cadr toks)))
		(values segs (cadr toks) #f)      ;; /a/b  button (subtree)
		(values (mx-take segs (- (length segs) 1)) (last segs) #t)))
	  (values '() first #f)))
     (else (error "style-sheet: bad selector" first)))))

;; --- sheet parsing ----------------------------------------------------

;; selector tokens: atoms at the head of the rule body, up to the
;; first property pair
(define (collect-sel-toks body)
  (let loop ((rest body) (acc '()))
    (if (and (pair? rest) (not (pair? (car rest))))
	(loop (cdr rest) (append acc (list (car rest))))
	acc)))

;; property forms: the tail starting at the first pair
(define (collect-prop-forms body)
  (let loop ((rest body))
    (cond
     ((null? rest) '())
     ((pair? (car rest)) rest)
     (else (loop (cdr rest))))))

(define (parse-style-sheet forms)
  (set! *style-color-tokens* '())
  (set! *style-font-tokens* '())
  (let ((body (if (and (pair? forms) (pair? (car forms))
		       (eq? (caar forms) 'style-sheet))
		  (cdar forms)
		  forms)))
    (let loop ((fs body) (rules '()))
      (if (null? fs)
	  (set! *style-sheet* (reverse rules))
	  (let ((f (car fs)))
	    (cond
	     ((and (pair? f) (eq? (car f) 'define-color))
	      (set! *style-color-tokens*
		    (alist-update (cadr f) (caddr f) *style-color-tokens*))
	      (loop (cdr fs) rules))
	     ((and (pair? f) (eq? (car f) 'define-font))
	      (set! *style-font-tokens*
		    (alist-update (cadr f) (parse-font-value (cddr f))
				  *style-font-tokens*))
	      (loop (cdr fs) rules))
	     ((and (pair? f) (eq? (car f) 'rule))
	      (let ((sel-toks (collect-sel-toks (cdr f)))
		    (prop-forms (collect-prop-forms (cdr f))))
		(call-with-values
		    (lambda () (parse-selector sel-toks))
		  (lambda (prefix final exact)
		    (let ((props (apply append (map parse-prop prop-forms))))
		      (loop (cdr fs)
			    (cons (list prefix final props exact) rules)))))))
	     (else (error "style-sheet: unknown form" f))))))))

(define *style-sheet-path* #f)
(define *style-sheet-mtime* 0)
(define *style-watcher-thread* #f)

(define (load-style-sheet path)
  (assert (file-exists? path) "style-sheet: file not found" path)
  (set! *style-sheet-path* path)
  (handle-exceptions ex #f
    (set! *style-sheet-mtime* (file-modification-time path)))
  (with-input-from-file path
    (lambda () (parse-style-sheet (read-all-sexprs (current-input-port))))))

;; Reload the style sheet from disk, recomputing styles for toplev (default *topwidget*)
;; and refreshing the GUI.
(define (reload-style-sheet #!optional (path *style-sheet-path*) (toplev *topwidget*))
  (let ((p (or path *style-sheet-path*)))
    (if (and p (file-exists? p))
	(begin
	  (load-style-sheet p)
	  (set! *resolved-fonts* '())
	  (set! *interned-colors* '())
	  (when toplev
	    (apply-styles toplev)
	    (update-w-h toplev)
	    (let ((x (or (guiobj-x toplev) 0))
		  (y (or (guiobj-y toplev) 0)))
	      (update-coords toplev x y))
	    (request-layout! toplev)
	    (set! *refresh* #t))
	  #t)
	#f)))

;; Check if the style sheet file has changed on disk; if so, reload it.
;; Returns #t if reloaded, #f otherwise.
(define (poll-style-sheet #!optional (path *style-sheet-path*) (toplev *topwidget*))
  (let ((p (or path *style-sheet-path*)))
    (and p
	 (file-exists? p)
	 (let ((mtime (handle-exceptions ex 0 (file-modification-time p))))
	   (and (> mtime *style-sheet-mtime*)
		(reload-style-sheet p toplev))))))

;; Start a background thread to watch the style sheet file and reload on edit.
(define (watch-style-sheet! #!optional (interval-sec 0.5) (path *style-sheet-path*) (toplev *topwidget*))
  (when *style-watcher-thread*
    (handle-exceptions ex #f (thread-terminate! *style-watcher-thread*)))
  (set! *style-watcher-thread*
	(thread-start!
	 (lambda ()
	   (let loop ()
	     (thread-sleep! interval-sec)
	     (poll-style-sheet path toplev)
	     (loop)))))
  *style-watcher-thread*)

(define (stop-watching-style-sheet!)
  (when *style-watcher-thread*
    (handle-exceptions ex #f (thread-terminate! *style-watcher-thread*)))
  (set! *style-watcher-thread* #f))

;; --- matching ----------------------------------------------------------

(define (segment-match? seg obj)
  (or (eq? seg (guiobj-name obj)) (eq? seg (guiobj-objtype obj))))

;; anc = ancestor chain BELOW the toplevel passed to apply-styles,
;; outermost first.  Exact path selectors must match the whole chain;
;; path+type selectors match any tail of it.
(define (rule-matches? rule obj anc)
  (let ((prefix (car rule)) (final (cadr rule)) (exact (list-ref rule 3)))
    (and (or (eq? final '*) (segment-match? final obj))
	 (if exact
	     (and (= (length anc) (length prefix))
		  (let loop ((p prefix) (a anc))
		    (if (null? p) #t
			(and (segment-match? (car p) (car a))
			     (loop (cdr p) (cdr a))))))
	     (and (>= (length anc) (length prefix))
		  (let loop ((p prefix) (a (mx-take-right anc (length prefix))))
		    (if (null? p) #t
			(and (segment-match? (car p) (car a))
			     (loop (cdr p) (cdr a))))))))))

(define (rule-specificity rule)
  (let ((prefix (car rule)) (final (cadr rule)) (exact (list-ref rule 3)))
    (cond
     (exact (+ 200 (length prefix)))         ;; exact path wins
     ((pair? prefix) (+ 100 (length prefix))) ;; path+type subtree
     ((eq? final '*) 0)
     (else 10))))

;; --- cascade -----------------------------------------------------------

;; assoc with equal? keys (list keys like (hover bg-color) work)
(define (style-alist-update alist key val)
  (let ((hit (assoc key alist)))
    (if hit
	(begin (set-cdr! hit val) alist)
	(cons (cons key val) alist))))

;; srfi-1 in this chicken lacks sort; stable insertion sort
(define (style-sort lst <?)
  (fold (lambda (x acc)
	  (let loop ((seen '()) (rest acc))
	    (cond
	     ((null? rest) (reverse (cons x seen)))
	     ((<? x (car rest)) (append (reverse seen) (list x) rest))
	     (else (loop (cons (car rest) seen) (cdr rest))))))
	'() lst))

(define (all-child-widgets obj)
  (let ((kids (append (guiobj-children obj)
		      (if (content-is-guiobj-list? obj) (guiobj-content obj) '())
		      (if (content-is-guiobj? obj) (list (guiobj-content obj)) '()))))
    (let dedupe ((in kids) (out '()))
      (if (null? in)
	  (reverse out)
	  (if (memq (car in) out)
	      (dedupe (cdr in) out)
	      (dedupe (cdr in) (cons (car in) out)))))))

(define (apply-styles toplev)
  (let walk ((obj toplev) (inherited '()) (anc '()))
    (let* ((rules (style-sort (filter (lambda (r) (rule-matches? r obj anc)) *style-sheet*)
			      (lambda (a b) (< (rule-specificity a) (rule-specificity b)))))
	   (own (fold (lambda (r acc)
			(fold (lambda (kv a) (style-alist-update a (car kv) (cdr kv)))
			      acc (caddr r)))
		      '() rules))
	   (computed (fold (lambda (kv acc) (style-alist-update acc (car kv) (cdr kv)))
			   (fold (lambda (kv acc) (style-alist-update acc (car kv) (cdr kv)))
				 '() inherited)
			   own))
	   (child-base (if (eq? #f (alist-ref 'inherit computed)) '() computed))
	   ;; path segments for children: ancestors below toplev
	   (child-anc (if (eq? obj toplev) anc (append anc (list obj)))))
      (guiobj-style-set! obj computed)
      (for-each (lambda (c) (walk c child-base child-anc))
		(all-child-widgets obj)))))

;; color token lookup for style-color (library names take precedence).
;; Returns the RAW (r g b) triple — conversion via native-color-proc
;; happens at draw time in style-color, never at sheet-load time.
(define (resolve-color-token name)
  (alist-ref name *style-color-tokens*))
