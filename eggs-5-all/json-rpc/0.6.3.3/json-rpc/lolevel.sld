(define-library (json-rpc lolevel)

(export json-rpc-handler-table
        json-rpc-log-level
        json-rpc-loop
        json-rpc-read
        json-rpc-reader
        json-rpc-write
        json-rpc-writer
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
        (json-rpc private)
        (json-rpc private compat)
        (only (srfi 1) filter)
        (srfi 69))

(cond-expand
 (chicken
  (import (scheme base)
          (only (chicken base)
                alist-ref)
          (chicken format)
          (only (chicken port)
                call-with-input-string
                with-input-from-string
                with-output-to-string)
          (only (chicken condition)
                print-error-message)
          (only (srfi 13)
                string-take)
          (scheme write)))
 (gambit
  (import (except (scheme base) guard)
          (scheme write)
          (rename (only (gambit)
                        call-with-input-string
                        r7rs-guard
                        with-output-to-file)
                  (r7rs-guard guard))
          (only (srfi 13)
                string-take
                string-tokenize
                string-trim
                string-trim-right)
          (only (srfi 14)
                char-set
                char-set-complement)
          (srfi 28)))
 (guile
  (import (only (scheme base)
                (scheme write)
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
                vector-map)
          (scheme char)
          (only (scheme inexact) infinite?)
          (srfi 13)
          (only (srfi 14)
                char-set
                char-set-complement)
          (srfi 28))))

(include "lolevel-impl.scm")
)
