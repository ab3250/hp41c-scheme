(define-library (lsp-server private transport)
  (export lsp-write lsp-read)

  (import (scheme base)
          (scheme write)
          (srfi 28)
          (srfi 180)
          (lsp-server private compat)
          (lsp-server private util)
          (json-rpc))

  (cond-expand
   (chicken-5
    (import (only (utf8-srfi-13)
                  string-take
                  string-tokenize
                  string-trim
                  string-trim-right)
            (only (utf8-srfi-14)
                  char-set
                  char-set-complement)))
   (chicken-6
    (import (only (srfi 13)
                  string-take
                  string-tokenize
                  string-trim
                  string-trim-right)
            (only (srfi 14)
                  char-set
                  char-set-complement)))
   (else))
  (cond-expand
   (chicken (import (only (chicken port)
                          call-with-input-string
                          call-with-output-string)
                    (lsp-server private chicken)))
   (gambit (import (only (srfi 13)
                         string-take
                         string-tokenize
                         string-trim
                         string-trim-right)
                   (only (srfi 14)
                        char-set
                        char-set-complement)
                   (lsp-server private gambit)
                   (only (gambit)
                         call-with-input-string
                         call-with-output-string)))
   (guile (import (only (srfi 13)
                        string-take
                        string-tokenize
                        string-trim
                        string-trim-right)
                  (only (srfi 14)
                        char-set
                        char-set-complement)
                  (lsp-server private guile)))
   (else))

  (include "transport-impl.scm"))
