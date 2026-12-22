(define-module (json-rpc)

#:export (define-request-handler
          json-rpc-call
          json-rpc-call/tcp
          json-rpc-delete-handler!
          json-rpc-install-handler!
          json-rpc-start-server/tcp
          json-rpc-send-notification
          json-rpc-send-request)

#:re-export (json-rpc-debug-on-error
             json-rpc-exit
             json-rpc-handler-table
             json-rpc-log-file
             json-rpc-log-level)

#:use-module ((scheme base)
              #:select (flush-output-port
                        eof-object
                        guard
                        input-port-open?
                        let-values
                        output-port-open?))
#:use-module (scheme char)
#:use-module (scheme write)
#:use-module (srfi srfi-1)
#:use-module (srfi srfi-13)
#:use-module (srfi srfi-28)
#:use-module (srfi srfi-69)
#:use-module (srfi srfi-180)
#:use-module ((json-rpc private) #:select (json-rpc-debug-on-error write-log json-rpc-log-file))
#:use-module (json-rpc lolevel)

#:declarative? #f)

;; ignored for now
(define tcp-read-timeout (make-parameter #f))

(define (tcp-listen tcp-port)
  (define sock (socket PF_INET SOCK_STREAM 0))
  (setsockopt sock SOL_SOCKET SO_REUSEADDR 1)
  (bind sock (make-socket-address AF_INET INADDR_LOOPBACK tcp-port))
  (listen sock 20)
  sock)

(define (tcp-accept listener)
  (define res (accept listener))
  (define port (car res))
  (values port port))

(define (tcp-connect tcp-address tcp-port)
  (define sock (socket PF_INET SOCK_STREAM 0))
  (define addr (inet-pton AF_INET tcp-address))
  (setsockopt sock SOL_SOCKET SO_REUSEADDR 1)
  (connect sock (make-socket-address AF_INET addr tcp-port))
  (values sock sock))

(define (tcp-close conn)
  (close conn))
