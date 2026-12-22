;;;; message-digest-basic.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Aug '17
;;;; Kon Lovett, May '10

;; Issues

(module message-digest-basic ()

(import scheme (chicken module))
(import
  message-digest-primitive
  message-digest-type
  message-digest-chunk
  message-digest-byte-vector
  message-digest-int)

(reexport
  message-digest-primitive
  message-digest-type
  message-digest-chunk
  message-digest-byte-vector
  message-digest-int)

) ;module message-digest-basic