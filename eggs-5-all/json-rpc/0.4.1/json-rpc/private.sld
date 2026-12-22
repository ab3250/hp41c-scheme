(define-library (json-rpc private)

(export json-rpc-log-file
        json-rpc-log-level
        satisfies-log-level?
        write-log)

(import (scheme base)
        (scheme case-lambda)
        (scheme file)
        (scheme write)
        (only (srfi 13) string-upcase)
        (srfi 28))

(cond-expand (guile (import (only (guile) open-file)))
             (else))

(include "private-impl.scm")
)
