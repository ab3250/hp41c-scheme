;;;; message-digest-utils.scm  -*- Scheme -*-

(module message-digest-utils ()

(import scheme (chicken module))
(import
  message-digest-chunk
  message-digest-support
  message-digest-byte-vector
  message-digest-int
  message-digest-srfi-4
  message-digest-update-item
  message-digest-item
  message-digest-port)

(reexport
  message-digest-chunk
  message-digest-support
  message-digest-byte-vector
  message-digest-int
  message-digest-srfi-4
  message-digest-update-item
  message-digest-item
  message-digest-port)

) ;module message-digest-utils
