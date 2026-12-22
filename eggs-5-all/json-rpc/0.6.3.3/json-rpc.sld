(define-library (json-rpc)

(export json-rpc-call
        json-rpc-call/tcp
        json-rpc-debug-on-error
        json-rpc-log-file
        json-rpc-log-level
        json-rpc-exit
        json-rpc-handler-table
        json-rpc-delete-handler!
        json-rpc-install-handler!
        json-rpc-send-request
        json-rpc-send-notification
        json-rpc-start-server/tcp

        define-request-handler)

(import (only (scheme base) flush-output-port)
        (scheme case-lambda)
        (scheme char)
        (scheme write)
        (json-rpc private)
        (json-rpc private compat)
        (json-rpc lolevel)
        (srfi 69))

(cond-expand
 (chicken-5 (import (except (r7rs)
                            string-length string-ref string-set! make-string string substring
                            string->list list->string string-fill! write-char read-char)
                    (only (chicken condition) print-error-message)
                    (chicken tcp)
                    (chicken format)))
 (chicken-6 (import (scheme base)
                    (only (chicken condition) print-error-message)
                    (chicken tcp)
                    (chicken format)))
 (gambit (import (except (scheme base) guard)
                 (rename (only (gambit) r7rs-guard)
                         (r7rs-guard guard))
                 (scheme write)
                 (srfi 28)))
 (guile (import (scheme base)
                (scheme write)
                (srfi 28)))
 (else))

(include "json-rpc-impl.scm"))
