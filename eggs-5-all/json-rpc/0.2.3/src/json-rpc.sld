(define-library (json-rpc)

(export json-rpc-call
        json-rpc-call/tcp
        json-rpc-log-file
        json-rpc-log-level
        json-rpc-exit
        json-rpc-handler-table
        json-rpc-start-server/tcp)

(import (chicken tcp)
        (medea)
        (r7rs)
        (scheme base)
        (scheme char)
        (scheme write)

        (json-rpc private)
        (json-rpc lolevel))

(cond-expand (guile (import (srfi srfi-28)))
             (else (import (srfi 28))))

(cond-expand
 (chicken (import (only (chicken condition) print-error-message)
                  (only (chicken base) case-lambda)))
 (else))

(include "json-rpc.scm"))
