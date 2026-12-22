;;;; message-digest-update-item.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Aug '17
;;;; Kon Lovett, Apr '12
;;;; Kon Lovett, May '10 (message-digest.scm)
;;;; Kon Lovett, Jan '06 (message-digest.scm)

(module message-digest-update-item

(;export
  message-digest-update-object
  message-digest-update-procedure
  message-digest-update-port
  message-digest-update-file)

(import scheme)
(import (chicken file))
(import (chicken base))
(import (chicken blob))
(import (only (chicken memory representation) number-of-bytes))
(import (only (chicken memory) pointer?))
(import (chicken type))
(import (only (chicken file posix) file-open file-close directory? open/rdonly #;open/nonblock))
(import (only type-errors-basic signal-type-error))
(import (only (check-errors sys) check-procedure check-input-port check-string))
(import (only miscmacros while*))
(import message-digest-primitive)
(import message-digest-type)
(import message-digest-chunk)
(import message-digest-support)

;; Support

;;

(include-relative "message-digest.types")

(define-type pathname string)

(define-type data-chunk (or blob string message-digest-raw-chunk))

(define-type start-index fixnum)
(define-type end-index (or false fixnum))

(define-type source-update (message-digest-primitive-context * fixnum -> void))
(define-type raw-update (message-digest-primitive-context * fixnum -> void))

(define-type data-generator (-> *))

(: message-digest-update-object (message-digest * #!rest -> void))
(: message-digest-update-procedure (message-digest data-generator -> void))
(: message-digest-update-port (message-digest input-port -> void))
(: message-digest-update-file (message-digest pathname -> void))

;; (Forward)

(: chunk-convert (* -> (or false data-chunk)))
(: object->bytevector-like (* -> (or false data-chunk)))

(: get-port-chunk-reader (input-port -> procedure))
(: get-fileno-chunk-reader (fixnum -> procedure))

(: updater (message-digest -> source-update))
(: raw-updater (message-digest -> raw-update))

(: do-object-update (symbol message-digest * start-index end-index -> void))
(: do-port-update (symbol message-digest input-port start-index end-index -> void))
(: do-procedure-update (symbol message-digest data-generator start-index end-index procedure -> void))
(: do-bytes-update (symbol message-digest * start-index end-index -> void))
(: do-prim-update (symbol message-digest-primitive-context * source-update raw-update start-index end-index -> void))

(: *message-digest-update-file/fileno (symbol message-digest pathname -> void))
(: *message-digest-update-file/port (symbol message-digest pathname -> void))

;;

;=> #f or data-chunk
(define-inline (chunk-convert obj)
  (and-let* ((cnv (message-digest-chunk-converter)))
    (cnv obj) ) )

(define-inline (get-port-chunk-reader port)
  ((message-digest-chunk-port-read-maker) port) )

(define-inline (get-fileno-chunk-reader fd)
  ((message-digest-chunk-fileno-read-maker) fd) )

(define-inline (updater md)
  (message-digest-primitive-update (message-digest-algorithm md)) )

(define-inline (raw-updater md)
  (message-digest-primitive-raw-update (message-digest-algorithm md)) )

;;

(define-inline (object->bytevector-like obj)
  (or (packed-vector->blob/shared obj)
      (chunk-convert obj)) )

;FIXME no start end args, blob/string only & caller can slice
;NOTE update ONLY works on in-memory blocks, so chunking a blob/string is silly

;FIXME need to compose bytes-update method w/ bytes-source method so no dispatch

(define (do-blob-update loc ctx src src-updt raw-updt start end)
  (let ((blb (blob/slice src start end)))
    (src-updt ctx blb (blob-size blb))) )

(define (do-raw-chunk-update loc ctx src src-updt raw-updt start end)
  (let ((obj (message-digest-raw-chunk-object src)))
      ;raw chunk only used w/ pointer so need raw update
      (unless raw-updt
        ;FIXME doesn't know which md primitive is providing the updater
        (error loc "primitive does not support raw-update") )
      ;FIXME xtra arg (message-digest-raw-chunk-start src)
      (raw-updt ctx obj (message-digest-raw-chunk-size src)) ) )

(define (do-prim-update loc ctx src src-updt raw-updt start end)
        ;simple bytes
  (cond ((blob? src)
          (do-blob-update loc ctx src src-updt raw-updt start end) )
        ((string? src)
          (let ((str (string/slice src start end)))
            (src-updt ctx str (string-length str))) )
        ((message-digest-raw-chunk? src)
          (do-raw-chunk-update loc ctx src src-updt raw-updt start end) )
        ;more complicated bytes
        ((object->bytevector-like src)
          => (cut do-prim-update loc ctx <> src-updt raw-updt start end) )
        ;too complicated bytes
        (else
          (signal-type-error loc "indigestible object" src) ) ) )

(define (do-procedure-update loc md next start end prim-updt)
  (let ((src-updt (updater md))
        (raw-updt (raw-updater md))
        (ctx (message-digest-context md)) )
    ;note the 'src' object (return of proc) may or may not be unique!
    (while* (next) (prim-updt loc ctx it src-updt raw-updt start end))
    ;do not return #f
    (void) ) )

;;

(define-inline (do-port-update loc md port start end)
  (do-procedure-update loc md (get-port-chunk-reader port) start end do-blob-update) )

(define-inline (do-bytes-update loc md src start end)
  (let ((src-updt (updater md))
        (raw-updt (raw-updater md))
        (ctx (message-digest-context md)) )
    (do-prim-update loc ctx src src-updt raw-updt start end) ) )

(define-inline (do-object-update loc md src start end)
  (cond ((input-port? src)    (do-port-update loc md src start end) )
        ((procedure? src)     (do-procedure-update loc md src start end do-prim-update) )
        (else                 (do-bytes-update loc md src start end) ) ) )

;;

(define (*message-digest-update-file/fileno loc md flnm)
  (let ((fd (file-open flnm #;(+ open/rdonly open/nonblock) open/rdonly)))
    (dynamic-wind
      void
      (lambda () (do-procedure-update loc md (get-fileno-chunk-reader fd) 0 #f do-raw-chunk-update) )
      (lambda () (file-close fd) ) ) )
  #; ;porta-potty
  (let ((fd (file-open flnm open/rdonly)))
    (handle-exceptions exn
        (begin
          (file-close fd)
          (abort exn) )
      (do-procedure-update loc md (get-fileno-chunk-reader fd) 0 #f do-prim-update) )
    (file-close fd) ) )

(define (*message-digest-update-file/port loc md flnm)
  (let ((in (open-input-file flnm)))
    (dynamic-wind
      void
      (lambda () (do-port-update loc md in 0 #f) )
      (lambda () (close-input-port in) ) ) )
  #; ;porta-potty
  (let ((in (open-input-file flnm)))
    (handle-exceptions exn
        (begin
          (close-input-port in)
          (abort exn) )
      (do-port-update loc md in 0 #f) )
    (close-input-port in) ) )

;; Update Operation

;;

(define (message-digest-update-object md obj . opts)
  (let-optionals* opts ((start 0)
                        (end #f) )
    (do-object-update
      'message-digest-update-object
      (check-message-digest 'message-digest-update-object md)
      obj
      start end) ) )

;;

(define (message-digest-update-procedure md proc)
  (do-procedure-update
    'message-digest-update-procedure
    (check-message-digest 'message-digest-update-procedure md)
    (check-procedure 'message-digest-update-procedure proc)
    0 #f
    do-prim-update) )

;;

(define (message-digest-update-port md port)
  (do-port-update
    'message-digest-update-port
    (check-message-digest 'message-digest-update-port md)
    (check-input-port 'message-digest-update-port port)
    0 #f) )

;;

(define (message-digest-update-file md flnm)
  (unless (file-exists? (check-string 'message-digest-update-file flnm))
    (error 'message-digest-update-file "no such file" flnm) )
  #; ;can't open a directory?
  (when (directory? flnm)
    (error 'message-digest-update-file "file is a directory" flnm) )
  (if (raw-updater (check-message-digest 'message-digest-update-file md))
      (*message-digest-update-file/fileno 'message-digest-update-file md flnm)
      (*message-digest-update-file/port 'message-digest-update-file md flnm) ) )

) ;module message-digest-update-item
