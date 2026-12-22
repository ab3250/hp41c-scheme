;; TODO: print-rule
;; TODO: nowiki
;; TODO: should be print-list, not all docs can render lists flat
(functor (chalk.functor (M (print-title
                            print-deflist
                            print-script
                            print-signature
                            print-paragraph
                            print-auto-toc
                            print-block
                            print-list-item
                            print-table
                            print-backend-head
                            print-backend-tail)))
    (generate-docs)
    (import (chicken module))
    (import scheme
            matchable
            (prefix (chicken format) chx:)
            (prefix (chicken string) chx:)
            (prefix (chicken base) chx:)
            (prefix (chicken file) chx:)
            (prefix (chicken io) chx:)
            (prefix (chicken port) chx:)
            (prefix (chicken pathname) chx:)
            (only (chicken base) unless when error include)
            (prefix (srfi 1) srfi-1:)
            M)

    (cond-expand
      (chicken-5
       (import (only (chicken base) make-parameter)))
      (else
       (import (only (scheme base) make-parameter))))

    (define old-definition-heading (make-parameter #f))
    (define print-definition-heading (make-parameter #f))


    (define (find-tag tag doc)
      (srfi-1:find (lambda (i)
                     (and (pair? i)
                          (not (null? i))
                          (equal? (car i) tag)))
                   doc))

    (define (document-free-signature exp)
      (if (find-tag '@sig exp)
          (document-define
           `(define placeholder
              @ ,exp
              placeholder)
           (car exp))
          (error "Free signature specification requires @sig" exp)))

    (define (document-define exp #!optional (type 'procedure) signature)
      (match exp
        ((_ sig '@ (? list? doc) body ...)
         (let* ((internal (find-tag '@internal doc)))
           (unless internal
             (let* ((sig-tag (find-tag '@sig doc))
                    (sig (or (and sig-tag (cadr sig-tag))
                             signature
                             (and (eqv? type 'parameter)
                                  (symbol? sig)
                                  (list sig '#!optional 'value))
                             (and (eqv? type 'procedure)
                                  (symbol? sig)
                                  (cons sig 'rest))
                             sig))
                    (paragraphs (srfi-1:filter string? doc))
                    (@to (find-tag '@to doc))
                    (@example (find-tag '@example doc))
                    (params (srfi-1:filter
                             (lambda (e)
                               (and (pair? e)
                                    (symbol? (car e))
                                    (not (chx:substring=? "@"
                                                              (symbol->string (car e))
                                                              0 0 1))))
                             doc)))
               (print-signature type sig #:to (and @to (cadr @to)) #:heading (print-definition-heading))
               (for-each print-paragraph paragraphs)
               (when (not (null? params))
                 (print-deflist params))
               (when @example
                 (document-script @example "scheme"))))))
        ((_ sig '@ (? string? doc) body ...)
         (print-signature type (or signature sig) #:heading (print-definition-heading))
         (print-paragraph doc))
        ((_ sig '@ (? (chx:complement (chx:disjoin list? string?)) doc) body ...)
         (error "Bad thing to be a docstring (must be list or string)" doc))
        (else (error "This should not happen; bad expression passed to document-define" exp))))

    (define (document-record exp)
      (match exp
        (('define-record name _ rec-doc slots ...)
         (let* ((internal (find-tag '@internal rec-doc))
                (paragraphs (srfi-1:filter string? rec-doc))
                (full (find-tag '@full rec-doc)))
           (unless internal
             (print-signature 'record name #:heading (print-definition-heading))
             (when full
               (print-signature 'procedure (cons (chx:symbol-append 'make '- name) slots)
                                #:heading
                          (print-definition-heading))
               (print-signature 'procedure (chx:symbol-append name '?)
                                #:heading
                          (print-definition-heading))
               (for-each
                (lambda (e)
                  (print-signature 'procedure (chx:symbol-append name '- e)
                                   #:heading
                             (print-definition-heading)))
                slots))
             (for-each print-paragraph paragraphs))))
        (('define-record-type name _ rec-doc constructor predicate (_ accessors . modifiers) ...)
         (let* ((internal (find-tag '@internal rec-doc))
                (paragraphs (srfi-1:filter string? rec-doc))
                (full (find-tag '@full rec-doc)))
           (print-signature 'record name #:heading (print-definition-heading))
           (unless internal
             (when full
               (print-signature 'procedure constructor #:heading (print-definition-heading))
               (print-signature 'procedure predicate #:heading (print-definition-heading))
               (for-each
                (lambda (accessor modifier)
                  (print-signature 'procedure accessor #:heading (print-definition-heading))
                  (unless (null? modifier)
                    (print-signature 'procedure (car modifier) #:heading (print-definition-heading))))
                accessors
                modifiers))
             (for-each print-paragraph paragraphs))))
        (else (chx:error "This should not happen; bad expression passed to document-record"))))

    (define (define-symbol? symbol)
      (let ((str (symbol->string symbol)))
        (and (>= (string-length str) 6)
             (chx:substring=? "define" str 0 0 6))))

    (define (document-expr exp #!optional relpath-dir)
      ;; (chx:print "expr")
      ;; (chx:print exp)
      (match exp
        (('begin exprs ...)
         (for-each document-expr exprs))
        (('define-syntax _ '@ _ _ ...)
         (document-define exp 'syntax))
        (((? define-symbol? _) _ '@
          ((and (or 'procedure 'macro 'syntax 'parameter 'constant
                    'string 'class 'method 'setter 'type)
                tag) . _) . _)
         (document-define exp tag))
        (('define ((? symbol? _) . _) '@ _ _ ...)
         (document-define exp))
        (('define (? symbol? name) '@ _ ('lambda args . _))
         (document-define exp 'procedure (cons name args)))
        (('define (? symbol? name) '@ _ ((or 'foreign-lambda 'foreign-safe-lambda) ret cname . args))
         (document-define exp 'procedure (cons name args)))
        (('define (? symbol? name) '@ _ ((or 'foreign-lambda* 'foreign-safe-lambda*) ret ((_ args) ...) body ...))
         (document-define exp 'procedure (cons name args)))
        (('define (? symbol? name) '@ _ ('make-parameter _ . _))
         (document-define exp 'parameter))
        (((or 'define 'define-foreign-variable) (? symbol? _) '@ _ . _)
         (document-define exp 'constant))
        (((or 'define-record 'define-record-type) (? symbol? _) '@ _ . _)
         (document-record exp))
        (('include file)
         (document-file file))
        (('include-relative file)
         (document-file (chx:make-pathname relpath-dir file)))
        (else)))

    (define (document-script script-exp #!optional highlight)
      (let ((docstr (srfi-1:filter string? script-exp))
            (highlight (if highlight
                           (list '@highlight highlight)
                           (find-tag '@highlight script-exp)))
            (pre (find-tag '@pre script-exp))
            (post (find-tag '@post script-exp)))
        (unless (null? docstr)
          (print-script
           docstr
           #:highlight (and highlight (cadr highlight))
           #:pre (and pre (cadr pre))
           #:post (and post (cadr post))))))



    ;; @(table
    ;;   (@header
    ;;    ("this" "that" "there"))
    ;;   ("hello" "there" "honk")
    ;;   ("hey" "there" "way"))

    ;; @(list "this"
    ;;        "that"
    ;;        ("this"
    ;;         (list "that"
    ;;               "honk")))
    (define (print-list list depth)
      (let ((list-type (car list)))
        (unless (memv list-type '(list numlist))
          (error "Unknown list type" list-type))
        (let loop ((items (cdr list))
                   (index (if (eqv? list-type 'numlist)
                              1
                              #f)))
          (cond ((null? items) #t)
                (else
                 (let ((item (car items)))
                   (if (and (list? item)
                            (not (null? (cdr item))))
                       (let* ((sublist (cadr item)))
                         (print-list-item (car item) depth index)
                         (print-list sublist (+ 1 depth))
                         (loop (cdr items) (and index (+ index 1))))
                       (begin
                         (print-list-item item depth index)
                         (loop (cdr items) (and index (+ index 1)))))))))))

    (define (nonnegative-integer? n)
      (and (integer? n) (>= n 0)))

    (define (document-free exp)
      (match exp
        (('script . rest)
         (unless (null? rest)
           (document-script exp)))
        (((or 'heading 'title '==) title)
         (print-title title 0))
        (((or 'heading 'title '==) (? nonnegative-integer? level) title)
         (print-title title level))
        (((or 'heading 'title '==) 'definition title)
         (let ((definition-level (print-definition-heading)))
           (if definition-level
               (print-title title definition-level)
               (error "No definition heading level specified" exp))))
        (((or 'subheading 'subtitle '===) title)
         (print-title title 1))
        (((or 'subsubheading 'subsubtitle '====) title)
         (print-title title 2))
        (((or 'subsubsubheading 'subsubsubtitle '=====) title)
         (print-title title 3))
        (('deflist . items)
         (unless (null? items)
           (print-deflist items)))
        (((or 'list 'numlist) . items)
         (unless (null? items)
           (print-list exp 0)
           (newline)))
        (('table . items)
         (let* ((header (find-tag '@header items))
                (rows (srfi-1:remove
                       (lambda (item)
                         (and (list? item)
                              (eqv? (car item) '@header)))
                       items))
                (first-row (car rows))
                (first-len (length first-row)))
           (unless (and (list? first-row)
                        (srfi-1:every (lambda (row)
                                        (and (list? row)
                                             (= (length row) first-len)))
                                      (cdr rows)))
             (error "Malformed chalk table, mismatched column count" exp))
           (when header
             (unless (and (not (null? (cdr header)))
                          (list? (cadr header)))
               (error "Bad chalk table header" header))
             (unless (= (length (cadr header)) first-len)
               (error "Bad chalk table header, mismatched column count" header)))
           ;; (when (and header))
           (print-table rows (and header (cadr header)))
           (newline)))
        (((? string? docstr) ...)
         (for-each print-paragraph docstr))
        ((? string? docstr)
         (print-paragraph docstr))
        (((or 'procedure 'macro 'syntax 'parameter 'constant 'read 'record
              'string 'class 'method 'setter 'type)
          signature . rest)
         (document-free-signature exp))
        (('definition-headings #f)
         (unless (old-definition-heading)
           (old-definition-heading (print-definition-heading))
           (print-definition-heading #f)))
        (('definition-headings 'default)
         (let ((old (old-definition-heading)))
           (when old
             (print-definition-heading old)
             (old-definition-heading #f))))
        (('definition-headings (? nonnegative-integer? level))
         (cond ((old-definition-heading)
                (error "Multiple definition heading specifications without reset to default" exp))
               (else
                (old-definition-heading (print-definition-heading))
                (print-definition-heading level))))
        (else
         (error "Unmatched chalk specification" exp))))

    (define (document-module exp #!key module-headers)
      (when module-headers
        (let ((module-name (cadr exp)))
          (print-title (chx:sprintf "Module: ~a" module-name) 1)))
      (let loop ((exp (cdddr exp)))
        (cond ((null? exp) (chx:void))
              ((eqv? (car exp) '@)
               (document-free (cadr exp))
               (loop (cddr exp)))
              (else
               (document-expr (car exp))
               (loop (cdr exp))))))

    (define (document-file file #!key module-headers)
      ;; (chx:print "file")
      (let ((relpath-dir (chx:pathname-directory file)))
        (call-with-input-file file
          (lambda (in)
            (let loop ((exp (read in)))
              (match exp
                ((? eof-object?)
                 (chx:void))
                (((or 'module 'define-library) . _)
                 ;; (chx:print "module")
                 (document-module exp #:module-headers module-headers)
                 (loop (read in)))
                ('@
                 (document-free (read in))
                 (loop (read in)))
                (else
                 (document-expr exp relpath-dir)
                 (loop (read in)))))))))

    (define (string-trim str test)
      (if (string=? str "")
          ""
          (let* ((len (string-length str))
                (max-start (- len 1)))
            (substring
             str
             (let loop ((index 0))
               (if (or (= index max-start)
                       (not (test (string-ref str index))))
                   index
                   (loop (+ index 1))))
             len))))

    (define (print-release-info release-info-file)
      (when (chx:file-exists? release-info-file)
        (print-title "Version History" 1)
        (call-with-input-file release-info-file
          (lambda (in)
            (print-deflist
             (let loop ((line (chx:read-line in)))
               (if (eof-object? line)
                   '()
                   (chx:call-with-input-string
                    line
                    (lambda (line-in)
                      (let ((expr (read line-in)))
                        (if (and (not (eof-object? expr))
                                 (eqv? (car expr) 'release))
                            (cons (list
                                   (cadr expr)
                                   (let ((descr (chx:read-string #f line-in)))
                                     (if (eof-object? descr)
                                         ""
                                         (string-trim
                                          descr
                                          (lambda (c)
                                            (or (char-whitespace? c)
                                                (char=? c #\;)))))))
                                  (loop (chx:read-line in)))
                            (loop (chx:read-line in)))))))))))))

    (define (get-egg-files egg-info)
      (let ((components (srfi-1:filter
                         (lambda (component)
                           (eqv? 'extension (car component)))
                         (chx:alist-ref 'components egg-info))))
        (map
         (lambda (c)
           (let ((source (chx:alist-ref 'source (cddr c))))
             (if source
                 (car source)
                 (chx:make-pathname #f (symbol->string (cadr c)) "scm"))))
         components)))

    (define (generate-docs #!key
                           input-files
                           module-headers
                           egg-file
                           prologue
                           epilogue
                           head
                           tail
                           egg-file
                           ignore-egg
                           release-info
                           ignore-release
                           maintainer-email
                           toc
                           (license-file "LICENSE")
                           no-license
                           (definition-headings #f))
      (print-definition-heading definition-headings)
      (let* ((egg-file (if ignore-egg #f egg-file))
             (release-info (if ignore-release #f release-info))
             (egg-info (if egg-file
                           (call-with-input-file egg-file read)
                           '()))
             (input-files (if (null? input-files)
                              (get-egg-files egg-info)
                              input-files))
             (maintainer (chx:alist-ref 'maintainer egg-info))
             (author (chx:alist-ref 'author egg-info))
             (synopsis (chx:alist-ref 'synopsis egg-info))
             (license-name (if no-license #f (chx:alist-ref 'license egg-info))))
        (print-backend-head)
        (when (and head (chx:file-exists? head))
          (document-file head))
        (when egg-file
          (print-title (chx:pathname-file egg-file))
          (when synopsis
            (chx:printf "~a\n\n" (car synopsis)))
          (when toc
            (print-auto-toc)))
        (when (and prologue (chx:file-exists? prologue))
          (document-file prologue))
        (do ((files input-files (cdr files)))
            ((null? files))
          (let ((file (car files)))
            (document-file file #:module-headers module-headers)))
        (when (and epilogue (chx:file-exists? epilogue))
          (document-file epilogue))
        (when maintainer
          (print-title "Maintainer" 1)
          (chx:printf "~a\n\n" (car maintainer))
          (when maintainer-email
            (chx:printf "~a\n\n" maintainer-email)))
        (when author
          (print-title "Author" 1)
          (chx:printf "~a\n\n" (car author)))
        (when release-info
          (print-release-info release-info))
        (unless no-license
          (print-title "License" 1))
        (when license-name
          (print-paragraph (car license-name)))
        (when (and (not no-license)
                   (chx:file-exists? license-file))
          (print-block (call-with-input-file license-file (lambda (port) (chx:read-string #f port)))))
        (when (and tail (chx:file-exists? tail))
          (document-file tail))
        (print-backend-tail))))
