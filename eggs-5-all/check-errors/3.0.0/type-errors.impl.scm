;;;; type-errors.impl.scm
;;;; Kon Lovett, Jul '18

;; Issues
;;
;; - The type error message is built so as to look like those of the Chicken
;; "core". This constraint necessarily means some knowledge of the use of the
;; indefinite article. So any I18N effort will either have some logic needed or
;; a change to the Chicken "core" form.
;;
;; Maybe "... not an integer" -> "... integer required" &
;; "... not a list" -> "... list required".

(import scheme
  (chicken syntax)
  (only (chicken string) ->string conc)
  (chicken foreign)
  (chicken type))

;;;

(define (->boolean obj)
  (and obj #t ) )

;(maybe a problem with expansion environment namespace pollution)
(define-for-syntax (symbolize . elts)
  (string->symbol (apply conc (map strip-syntax elts))) )

;;

(define (make-bad-argument-message #!optional argnam)
  (if (not argnam)
    "bad argument"
    (conc "bad " #\` argnam #\' " argument") ) )

(define (make-type-name-message typnam)
  (or
    (localized-type-name-message typnam)
    (->string typnam)) )

(define (make-error-type-message typnam #!optional argnam)
  (string-append
    (make-bad-argument-message argnam)
    " type - not "
    (make-type-name-message typnam)) )

;;

(define (signal-bounds-error loc . objs)
  (apply ##sys#signal-hook #:bounds-error loc objs) )

(define (signal-type-error loc . objs)
  (apply ##sys#signal-hook #:type-error loc objs) )

;;

(define (error-argument-type loc obj typnam #!optional argnam)
  (signal-type-error loc (make-error-type-message typnam argnam) obj) )

;;

(define (warning-argument-type loc obj typnam #!optional argnam)
  (let* (
    (typmsg (make-error-type-message typnam argnam))
    (locmsg (if loc (string-append (location-message loc) " ") ""))
    (wrn-msg (conc locmsg typmsg ": " obj)) )
    (warning wrn-msg) ) )

(define (location-message loc)
  (conc #\( loc #\)) )

;;

; <symbol>          : <typnam> is "<symbol>"
; <symbol> <string> : <typnam> is <string>
; ->
; (define (error-<symbol> loc obj #!optional argnam)
;   (error-argument-type loc obj <typnam> argnam) )

(define-syntax define-error-type
  (er-macro-transformer
    (lambda (frm rnm cmp)
      (let (
        (_define (rnm 'define))
        (_#!optional (rnm '#!optional))
        (_error-argument-type (rnm 'error-argument-type)) )
        (let* (
          (typ (cadr frm))
          (typstr (symbol->string typ))
          (typnam (if (null? (cddr frm)) typstr (caddr frm)))
          (nam (string->symbol (string-append "error-" typstr))) )
          `(,_define (,nam loc obj ,_#!optional argnam)
             (,_error-argument-type loc obj ,typnam argnam) ) ) ) ) ) )

;;

(define (error-bound-value loc obj tag #!optional argnam)
	(error-argument-type loc "#<unbound>" "bound-value" argnam) )

(define (error-defined-value loc obj tag #!optional argnam)
	(error-argument-type loc "#<unspecified>" "defined-value" argnam) )

(define-error-type number)
(define-error-type fixnum)
(define-error-type flonum)
(define-error-type integer)
(define-error-type real)
(define-error-type complex)
(define-error-type rational)
(define-error-type exact)
(define-error-type inexact)
(define-error-type positive-number)
(define-error-type natural-number)
(define-error-type negative-number)
(define-error-type non-positive-number)
(define-error-type positive-fixnum)
(define-error-type natural-fixnum)
(define-error-type negative-fixnum)
(define-error-type non-positive-fixnum)
(define-error-type positive-integer)
(define-error-type natural-integer)
(define-error-type negative-integer)
(define-error-type non-positive-integer)
(define-error-type procedure)
(define error-closure error-procedure)
(define-error-type input-port)
(define-error-type output-port)
(define-error-type list)
(define-error-type pair)
(define-error-type blob)
(define-error-type vector)
(define-error-type symbol)
(define-error-type keyword)
(define-error-type string)
(define-error-type char)
(define-error-type boolean)
(define-error-type plist "property-list")
(define-error-type alist "association-list")

(define (*error-structure loc obj kndnam tag argnam)
  ;kndnam & tag are symbol | string | ...
	(error-argument-type loc obj (conc kndnam " " tag) argnam) )

(define (error-structure loc obj tag #!optional argnam)
	(*error-structure loc obj "structure" tag argnam) )

(define (error-record loc obj tag #!optional argnam)
	(*error-structure loc obj "record" tag argnam) )

(define (error-record-type loc obj tag #!optional argnam)
	(*error-structure loc obj "record-type" tag argnam) )

(define (error-range loc start end #!optional argnam)
  (signal-bounds-error
    loc
    (make-bad-argument-message argnam)
    start end) )

(define (error-interval loc num lft min max rgt #!optional argnam)
  (signal-bounds-error
    loc
    (conc (make-bad-argument-message argnam) " must be in " lft min " " max rgt)
    num) )

(define +left-open-interval+ '|(|)     ;'|]|
(define +right-open-interval+ '|)|)    ;'|[|

(define +left-closed-interval+ '|[|)
(define +right-closed-interval+ '|]|)

(define (error-closed-interval loc num min max #!optional argnam)
  (error-interval loc num +left-closed-interval+ min max +right-closed-interval+ argnam))

(define (error-open-interval loc num min max #!optional argnam)
  (error-interval loc num +left-open-interval+ min max +right-open-interval+ argnam))

(define (error-half-open-interval loc num min max #!optional argnam)
  (error-interval loc num +left-open-interval+ min max +right-closed-interval+ argnam))

(define (error-half-closed-interval loc num min max #!optional argnam)
  (error-interval loc num +left-closed-interval+ min max +right-open-interval+ argnam))

(define (error-minimum-argument-count loc argc minargc)
  (##sys#signal-hook #:arity-error loc
    (conc "too few arguments - received " argc " but expected " minargc))
  #; ;int & foreign-value unrecognized, & foreign is imported
  (##sys#error-hook
    (foreign-value "C_BAD_MINIMUM_ARGUMENT_COUNT_ERROR" int)
    loc
    minargc argc #f) )

(define (error-argument-count loc argc maxargc)
  (##sys#signal-hook #:arity-error loc
    (conc "bad argument count - received " argc " but expected " maxargc))
  #; ;int & foreign-value unrecognized, & foreign is imported
  (##sys#error-hook
    (foreign-value "C_BAD_ARGUMENT_COUNT_ERROR" int)
    loc
    maxargc argc #f) )

;;;

;;

(define (localized-type-name-message typnam)
  ;FIXME en only
  (conc (appropriate-indefinite-article typnam) " " typnam) )

;;

(define +english-vowels+ '(#\a #\e #\i #\o #\u))
(define +english-indefinite-articles+ '(an a))

(define (vowel? ch)
  (->boolean (memq ch +english-vowels+)) )

(define (appropriate-indefinite-article wrd)
  (let ((s (->string wrd)))
    (if (vowel? (string-ref s 0))
      (car +english-indefinite-articles+)
      (cadr +english-indefinite-articles+) ) ) )
