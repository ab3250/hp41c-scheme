;;;; remote-mailbox.types.scm  -*- Scheme -*-
;;;; Kon Lovett, Nov '21

;; Include File

(define-type mailbox-name symbol)
(define-type tcp-port-no fixnum)
(define-type hostname string)
(define-type mailbox (struct mailbox))
(define-type mutex (struct mutex))

(define-type remote-mailbox-server (struct remote-mailbox-server))

(define-type symbol-map mutex)
