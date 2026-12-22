(define-library
    (srfi 225 core)
  (import (scheme base)
          (scheme case-lambda)
          (srfi 1)
          (srfi 128)
          (srfi 225 indexes)
          (srfi 145))
  (export make-dto-private
          make-modified-dto
          procvec
          dict-procedures-count)
  (include-library-declarations "core-exports.scm")
  (include "core-impl.scm"))
