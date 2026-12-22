(define-library (json-rpc private)

(export json-rpc-log-level
        write-log)

(import (scheme base)
        (scheme write))

(cond-expand (guile (import (srfi srfi-13)
                            (srfi srfi-28)))
             (else (import (srfi 13)
                           (srfi 28))))

(include "private.scm"))
