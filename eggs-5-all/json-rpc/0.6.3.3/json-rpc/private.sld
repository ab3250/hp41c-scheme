(define-library (json-rpc private)

(export json-rpc-debug-on-error
        json-rpc-log-file
        json-rpc-log-level
        read-all
        satisfies-log-level?
        write-log)

(import (scheme base)
        (scheme case-lambda)
        (scheme file)
        (scheme write))

(cond-expand (chicken (import (chicken format)
                              (only (srfi 13) string-upcase)))
             (guile (import (only (guile) open-file)
                            (scheme write)
                            (only (srfi 13) string-upcase)
                            (srfi 28)))
             (else (import (scheme write)
                           (only (srfi 13) string-upcase)
                           (srfi 28))))

(include "private-impl.scm")
)
