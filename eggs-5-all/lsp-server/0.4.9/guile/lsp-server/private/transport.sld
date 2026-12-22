(define-module (lsp-server private transport)

#:export (lsp-write lsp-read)

#:use-module ((scheme base)
              #:select (bytevector-length
                        flush-output-port
                        string->utf8))
#:use-module (scheme write)
#:use-module ((srfi srfi-13)
              #:select (string-take
                        string-tokenize
                        string-trim
                        string-trim-right))
#:use-module ((srfi srfi-14)
              #:select (char-set char-set-complement))
#:use-module (srfi srfi-28)
#:use-module (srfi srfi-180)
#:use-module (lsp-server private compat)
#:use-module (lsp-server private guile)
#:use-module (lsp-server private util)
#:use-module (json-rpc)
#:declarative? #f)
