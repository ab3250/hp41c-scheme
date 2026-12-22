;;;; apropos-csi.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Oct '17
;;;; Kon Lovett, Mar '09
;;;; From the Chicken 4 core, Version 4.0.0x5 - SVN rev. 13662

;; Issues
;;
;; - old csi option
;; ; {{search|mode pre[fix]|suff[ix]|#t}} : {{#:search-mode #:prefix|#:suffix|#t}}
;; ; {{SEARCH-MODE}} : Either {{#:prefix}}, {{#:suffix}}, or {{#t}} for contains. The default is {{#t}}.
;;
;; - cannot use ',?' since ',' read by read

(module apropos-csi ()

(import scheme)
(import (chicken base))
(import (chicken platform))
(import (chicken io))
(import (chicken port))
(import (only (srfi 1) first cons* reverse!))
;Warning: the following extensions are not currently installed: chicken.csi
(import (only (chicken csi) toplevel-command))
(import apropos-api)

;;; Bug Support

(define-syntax apropos-toplevel-command
  (syntax-rules ()
    ((apropos-toplevel-command arg0 ...)
      (chicken.csi#toplevel-command arg0 ...) ) ) )

;;; Support

;; string extensions

(define (string-fixed-length x n #!optional (pad #\space) (tag "..."))
  (let* (
    (rem (- n (string-length x)))
    (shorter? (positive? rem)) )
    (if shorter?
      (string-append x (make-string rem pad))
      (string-append (substring x 0 (- n (string-length tag))) tag) ) ) )

;; Constants

(define-constant CSI-HELP-HEAD-WIDTH 18)

(define (csi-help-command-pad x)
  (string-fixed-length x CSI-HELP-HEAD-WIDTH) )

(define (csi-help cmd arg)
  (string-append (string-fixed-length cmd CSI-HELP-HEAD-WIDTH) arg) )

;rmvd ", raw, base [#]"
(define CSI-HELP
  (csi-help
    ",a PATT ARG..."
    "Apropos of PATT with ARG from help, mac, ci, sort nam|mod|typ|#f, split nam|mod|#f"))

(define-constant HELP-TEXT
#<<EOS
Pattern:

 The pattern PATT is a symbol, string, sre (see irregex), or quoted. Symbols &
 strings are interpreted as a substring match.

 The quoted PATT:

  '(PATT . PATT)  performs as if `PATT+PATT split module+name` worked.
  '(PATT . _)     synonym for `PATT split module`.
  '(_ . PATT)     synonym for `PATT split name`.
  '(_ . _)        synonym for `(: (* any))` or match any.

  '<atom>         interpret `<atom>` as an irregex.

Arguments:

 help              This message
 macros            Include macro bound symbols
 ci | case-insensitive
                   Pattern has no capitals
 sort name | module | type | #f
                   Order items; optional when last argument
 split name | module | #f
                   Pattern match component; optional when last argument
                   (also see the '(_ . _) pattern)
 imp | imported    Only imported identifiers, otherwise global symbols
 all               Means `ci mac`
 krl               Means `all sort mod`
 base              For number valued pattern
 raw               No listing symbol interpretation (i.e. x123 ~> x)
 internal          Include internal "modules"
EOS
)

;;;
;;; REPL Integeration
;;;

(define (interp-split-arg loc arg)
  (case arg
    ((n nam name)     #:name)
    ((m mod module)   #:module)
    (else
      (if (not arg)
        #f
        (error-apropos-sort-key loc "unknown split key" arg) ) ) ) )

(define (interp-sort-arg loc arg)
  (case arg
    ((n nam name)     #:name)
    ((m mod module)   #:module)
    ((t typ type)     #:type)
    (else
      (if (not arg)
        #f
        (error-apropos-sort-key loc "unknown sort key" arg) ) ) ) )

(define (display-apropos-help)
  (print CSI-HELP)
  (print)
  (print HELP-TEXT) )

(define (parse-csi-apropos-arguments iargs)
  (let* (
    (1st (and (not (zero? (length iargs))) (first iargs)))
    (rest (if 1st (cdr iargs) '())) )
    (let loop ((args rest) (oargs `(,1st)))
      ;
      (define (restargs next optarg?)
        (cond
          ((null? next)
            '() )
          (optarg?
            (cdr next))
          (else
            next ) ) )
      ;
      (define (arg-next kwd init #!optional optarg?)
        ;
        (define (thisargs next kwd init optarg?)
          (cond
            ((null? next)
              (cons* init kwd oargs))
            (optarg?
              (cons* (optarg? (car next)) kwd oargs))
            (else
              (cons* init kwd oargs) ) ) )
        ;
        (let* (
          (next (cdr args))
          (args (restargs next optarg?))
          (oargs (thisargs next kwd init optarg?) ) )
          ;
          (loop args oargs) ) )
      ;
      (if (null? args)
        ; original ordering
        (reverse! oargs)
        ;csi-apropos-syntax => keyword-apropos-syntax
        (let ((arg (car args)))
          (case arg
            ;
            ((krl)
              (loop
                (restargs (cons* 'all (cdr args)) #f)
                (cons* #:module #:sort oargs)))
            ;
            ((all)
              (loop
                (restargs (cdr args) #f)
                (cons* #t #:case-insensitive? #t #:macros? oargs)))
            ;
            ((imp imported)
              (arg-next #:imported? #t))
            ;
            ((mac macros)
              (arg-next #:macros? #t))
            ;
            ((ci case-insensitive)
              (arg-next #:case-insensitive? #t))
            ;
            ((internal)
              (arg-next #:internal? #t))
            ;
            ((raw)
              (arg-next #:raw? #t))
            ;
            ((base)
              (arg-next #:base (apropos-default-base) (cut check-apropos-number-base ',a <>)))
            ;
            ((sort)
              (arg-next #:sort #:type (cut interp-sort-arg ',a <>)))
            ;
            ((split)
              (arg-next #:split #f (cut interp-split-arg ',a <>)))
            ;
            ((help)
              (loop '() '()))
            ;
            (else
              (loop (cdr args) (cons arg oargs)) ) ) ) )  ) ) )

(define (csi-apropos-command)
  ;FIXME could be empty of args
  (let* (
    (cmdlin (read-line))
    (args (with-input-from-string cmdlin read-list))
    (apropos-args (parse-csi-apropos-arguments args)) )
    ;NOTE will not dump the symbol-table unless explicit - use '(: (* any))
    (cond
      ((null? apropos-args)
        (display-apropos-help) )
      ((null? (cdr apropos-args))
        (apply apropos (car apropos-args) (apropos-default-options)) )
      (else
        (apply apropos apropos-args) ) ) ) )

;;; Main

(when (feature? csi:)
  (apropos-toplevel-command 'a csi-apropos-command CSI-HELP) )

) ;module apropos-csi
