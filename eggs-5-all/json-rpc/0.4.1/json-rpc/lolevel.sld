(define-library (json-rpc lolevel)

(export json-rpc-handler-table
        json-rpc-log-level
        json-rpc-loop
        json-rpc-read
        json-rpc-write
        json-rpc-version
        json-rpc-exit

        custom-error-codes
        make-json-rpc-custom-error
        make-json-rpc-internal-error
        make-json-rpc-invalid-request-error
        json-rpc-error?
        json-rpc-custom-error?
        json-rpc-invalid-request-error?
        json-rpc-internal-error?
        json-rpc-parse-error?)

(import (scheme char)
        (scheme write)
        (json-rpc private)
        (json-rpc private compat)
        (only (srfi 1) filter)
        (srfi 28)
        (srfi 69))

(cond-expand
 (chicken
  (import (scheme base)
          (only (chicken base)
                alist-ref)
          (only (chicken port)
                with-output-to-string)
          (only (chicken condition)
                print-error-message)
          (only (srfi 13)
                string-take
                string-trim
                string-trim-right)
          (srfi 180)))
 (gambit
  (import (except (scheme base) guard)
          (rename (only (gambit)
                        r7rs-guard
                        with-output-to-file)
                  (r7rs-guard guard))
          (only (srfi 13)
                string-take
                string-trim
                string-trim-right)))
 (guile
  (import (only (scheme base)
                define-record-type
                eof-object
                flush-output-port
                guard
                read-bytevector
                read-error?
                read-line
                textual-port?
                utf8->string
                vector-for-each
                vector-map
                write-string)
          (scheme char)
          (only (scheme inexact) infinite?)
          (srfi 13))))

(include "lolevel-impl.scm")
)
