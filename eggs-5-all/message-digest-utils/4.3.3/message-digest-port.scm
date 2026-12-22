;;;; message-digest-port.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Aug '17
;;;; Kon Lovett, May '10

;; Issues
;;
;; - Use of sys namespace routines.

(declare
  (bound-to-procedure
    ##sys#slot ##sys#setslot
    ##sys#port-data ##sys#set-port-data!))

(module message-digest-port

(;export
  digest-output-port? check-digest-output-port error-digest-output-port
  digest-output-port-name
  open-output-digest
  get-output-digest
  call-with-output-digest
  with-output-to-digest)

(import scheme
  (chicken base)
  (chicken type)
  (only (chicken blob) blob?)
  (only (chicken string) ->string)
  (only (chicken port) make-output-port with-output-to-port)
  (only (srfi 13) string-suffix-length-ci)
  (only type-checks-basic define-check+error-type)
  (only (check-errors sys) check-output-port check-procedure)
  (only type-errors-basic error-argument-type make-error-type-message signal-type-error)
  message-digest-primitive
  message-digest-type
  message-digest-item
  message-digest-byte-vector)

(include "message-digest.types")

(: make-digest-port-name (message-digest-primitive --> string))
(: open-output-digest (message-digest-kind -> digest-output-port))
(: digest-output-port? (* -> boolean : digest-output-port))
(: digest-output-port-name (digest-output-port --> string))
(: *close-output-digest (symbol digest-output-port message-digest-result-form -> message-digest-result-type))
(: get-output-digest (digest-output-port #!rest -> message-digest-result-type))
(: call-with-output-digest (message-digest-kind procedure #!rest -> message-digest-result-type))
(: with-output-to-digest (message-digest-kind procedure #!rest -> message-digest-result-type))

;;

(define PORT-TAG 'digest)

(define PRIMITIVE-NAME-SUFFIXES '("p" "-primitive"))

;;% for primitive

(define (%port-type p) (##sys#slot p 7) )
(define (%port-type-set! p t) (##sys#setslot p 7 t) )
(define (%port-name p) (##sys#slot p 3) )
(define (%set-port-name! p s) (##sys#setslot p 3 s) )
(define (%port-data p) (##sys#port-data p) )
(define (%set-port-data! p s) (##sys#set-port-data! p s) )

;;

(define (check-open-port loc obj #!optional argnam)
  (if (port-closed? obj)
      (error-argument-type loc obj "open port" argnam)
      obj ) )

(define (check-open-digest-output-port loc obj)
  (let ((port (%port-type (check-open-port loc (check-output-port loc obj)))))
    (unless (eq? PORT-TAG port)
      (signal-type-error loc (make-error-type-message 'digest-output-port) obj) ) )
  obj )

;Synthesize a port-name from a primitive-name
;
(define make-digest-port-name
  ;need byte-oriented semantics
  (let ((substring substring))
    (lambda (mdp)
      (let* ((nam
              (->string (or (message-digest-primitive-name mdp) 'md)))
             ;strip trailing (why ?)
             (remlen
               ;longest suffix length or negative
               (foldl
                 (lambda (remlen suf)
                   (max remlen (string-suffix-length-ci nam suf)) )
                 -1
                 PRIMITIVE-NAME-SUFFIXES))
             (nam
               (if (positive? remlen)
                   (substring nam 0 (- (string-length nam) remlen))
                   nam)) )
        (string-append "(" nam ")") ) ) ) )

;;; Message Digest Output Port API

(define (open-output-digest mdk)
  (let* ((md (initialized-message-digest mdk))
         (mdp (message-digest-algorithm md))
    (writer (lambda (obj)
              (cond ((string? obj)
                      (message-digest-update-string md obj))
                    ((blob? obj)
                      (message-digest-update-blob md obj))
                    ;FIXME ...
                    (else
                      (message-digest-object md obj)))))
    ;use default close behavior
    (port   (make-output-port writer void)) )
    (%set-port-data! port md)
    (%port-type-set! port PORT-TAG)
    (%set-port-name! port (make-digest-port-name mdp))
    port ) )

;
(define (digest-output-port? obj)
  (and (output-port? obj)
       (eq? PORT-TAG (%port-type obj)) ) )

(define-check+error-type digest-output-port)

(define (digest-output-port-name port)
  (%port-name (check-digest-output-port 'digest-output-port-name port)) )

(define (get-output-digest port . opts)
  (check-open-digest-output-port 'get-output-digest port)
  (let ((restyp (optional opts (message-digest-result-form))))
    ;FIXME must be restyp
    (let ((res (finalize-message-digest (%port-data port) restyp)))
      (close-output-port port)
      res ) ) )

;;

(define (call-with-output-digest mdk proc . opts)
  (check-procedure 'call-with-output-digest proc)
  (let ((restyp (optional opts (message-digest-result-form))))
    ;FIXME must be restyp
    (let ((port (open-output-digest mdk)))
      (dynamic-wind
        void
        (lambda () (proc port) (finalize-message-digest (%port-data port) restyp))
        (lambda () (close-output-port port))) ) ) )

(define (with-output-to-digest mdk thunk . opts)
  (let ((restyp (optional opts (message-digest-result-form))))
    ;FIXME must be restyp
    (call-with-output-digest mdk (cut with-output-to-port <> thunk) restyp) ) )

) ;module message-digest
