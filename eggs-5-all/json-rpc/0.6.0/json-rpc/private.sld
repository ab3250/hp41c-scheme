(define-library (json-rpc private)

(export json-rpc-log-file
        json-rpc-log-level
        read-all
        satisfies-log-level?
        write-log)

(import (scheme base)
        (scheme case-lambda)
        (scheme file)
        (scheme write)
        (srfi 28))

(cond-expand (chicken (import (only (srfi 13) string-upcase)))
             (guile (import (only (guile) open-file)
                            (scheme write)
                            (only (srfi 13) string-upcase)))
             (else (import (scheme write)
                           (only (srfi 13) string-upcase))))

(include "private-impl.scm")
)
