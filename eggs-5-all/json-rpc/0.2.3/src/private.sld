(define-library (json-rpc private)

(export json-rpc-log-file
        json-rpc-log-level
        write-log)

(import scheme
        (scheme base)
        (scheme write))

(cond-expand (guile (import (srfi srfi-13)
                            (srfi srfi-28)))
             (else (import (srfi 13)
                           (srfi 28))))

(include "private.scm"))
