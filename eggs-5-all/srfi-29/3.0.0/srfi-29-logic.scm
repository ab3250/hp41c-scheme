;;;; srfi-29-logic.scm
;;;; Kon Lovett, Jun '17
;;;; Kon Lovett,
;;;; Kon Lovett, Dec '05

;; Issues
;;
;; - Uses `module-rename' to construct a module qualified identifier; copied
;; from unit modules.

(declare
  (bound-to-procedure
    ##sys#symbol-has-toplevel-binding?
    ##sys#string->symbol))

(module srfi-29-logic

(;export
  load-localized-compiled-code)

(import scheme
  (chicken base)
  (only (chicken load) load-library load-relative load-noisily)
  (only (chicken format) format)
  (only (chicken pathname) make-pathname pathname-directory decompose-pathname)
  (only (chicken file) delete-file* create-directory delete-directory directory file-exists?)
  (only (chicken file posix) directory?)
  (only (chicken platform) register-feature!)
  utf8
  (only utf8-srfi-13 string-downcase)
  (only (srfi 1)
    first second third
    map! reverse! every drop-right!
    remove remove! list-copy)
  (only locale current-locale-components locale-component-ref)
  (only type-checks
    check-procedure check-symbol check-string check-list
    define-check+error-type)
  (only type-errors-basic error-bound-value)
  (srfi 29))

;;NOTE Symbol table access (unsupported)

(define (%global-bound? sym) (##sys#symbol-has-toplevel-binding? sym))

(define (%global-ref sym) (##sys#slot sym 0))

;;; "Logic Bundle"

;; Support

;;(unit modules)

(define (module-rename sym prefix)
  (##sys#string->symbol
   (string-append
    (##sys#slot prefix 1)
    "#"
    (##sys#slot sym 1) ) ) )

;Support both "styles" of alist element: (key . (value ...)) & (key . value)
;where value is assumed to be an atom.
;Assumes valid argument!
(define (alist-element-atomic-value p)
  (if (pair? (cdr p))
    (cadr p)
    (cdr p)) )

;Assumes valid argument!
(define (make-identifier ident)
  (if (pair? ident)
    ;qualified name
    (module-rename (alist-element-atomic-value ident) (car ident))
    ;unqualified name
    ident ) )

;Assumes valid argument!
(define (required-global-ref loc ident)
  (let (
    (ident (make-identifier ident)) )
    (if (and ident (%global-bound? ident))
      (%global-ref ident)
      (error-bound-value loc (void) ident) ) ) )

;; Form checks

(define (template-identifier-name? obj)
  (or
    (symbol? obj)
    (and
      (pair? obj)
      (symbol? (car obj))
      (symbol? (alist-element-atomic-value obj)))) )

(define-check+error-type template-identifier-name)

(define (check-template-variable-name loc pkgnam obj #!optional argnam)
  (check-template-identifier-name
    loc
    (required-localized-template pkgnam (check-symbol loc obj argnam))
    argnam)
  obj )

(define (check-template-variable-names loc pkgnam obj #!optional argnam)
  (for-each
    (cut check-template-variable-name loc pkgnam <> argnam)
    (check-list loc obj argnam))
  obj )

;;

(define (load-localized-compiled-code libspec pkgnam var-tplnams)
  (check-package-name 'load-localized-compiled-code pkgnam)
  (*load-localized-compiled-code
    libspec
    pkgnam
    (check-template-variable-names 'load-localized-compiled-code pkgnam var-tplnams)) )

;;

(define (*load-localized-compiled-code libspec pkgnam var-tplnams)
  (*load-code 'load-localized-compiled-code libspec)
  (fixup-references 'load-localized-compiled-code pkgnam var-tplnams) )

;There must be a better way using sys namespace operations.
;(Chicken 4.2.2 had a query for ALL loaded binaries.
;KRL dloader branch still does.)

; A `library-name' is a pathname or unitname.
(define *loaded-library-names* '())

(define (*load-code loc libspec)
  (let (
    (unit
      (let ((itm (if (pair? libspec) (first libspec) libspec)))
        (and (symbol? itm) itm)))
    (path
      (let ((itm (if (pair? libspec) (second libspec) libspec)))
        (and (string? itm) itm))) )
    ;pathname is preferred to a unitname
    (let (
      (pn (or path unit)) )
      (unless (member pn *loaded-library-names*)
        (cond
          ;Library Unit w/ path
          ((and unit path)
            (load-library unit path) )
          ;Library Unit
          (unit
            (load-library unit) )
          ;Must be absolute pathaname, otherwise pathname is relative to
          ;the "current file"
          (path
            (load-relative path) )
          (else
            (error loc "invalid library load specificiation" libspec) ) )
        (set! *loaded-library-names* (cons pn *loaded-library-names*)) ) ) ) )

(define (fixup-references loc pkgnam var-tplnams)
  (for-each
    (lambda (tplnam)
      (localized-template-set!
        pkgnam tplnam
        (required-global-ref loc (required-localized-template pkgnam tplnam))) )
    var-tplnams) )

;;;

(register-feature! 'srfi-29-logic)

) ;module srfi-29-logic

