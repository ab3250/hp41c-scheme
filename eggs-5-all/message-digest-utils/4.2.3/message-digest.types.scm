;;;; message-digest.types.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Mar '18

;; Include File

(include "message-digest-primitive.types")
(include "message-digest-type.types")

(define-type message-digest-raw-chunk (struct message-digest-raw-chunk))

(define-type message-digest-byte-order symbol)

(define-type digest-output-port output-port)
