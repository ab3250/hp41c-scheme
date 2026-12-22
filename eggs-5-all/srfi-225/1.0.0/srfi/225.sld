(define-library
    (srfi 225)
  (import
   (scheme base)
   (srfi 1)
   (srfi 128)
   (srfi 225 core)
   (srfi 225 default-impl)
   (srfi 225 indexes)
   (srfi 225 alist-impl)
   (srfi 225 srfi-69-impl)
   (srfi 225 srfi-146-impl)
   (srfi 225 srfi-146-hash-impl))
  (include-library-declarations "225/core-exports.scm")
  (include-library-declarations "225/indexes-exports.scm")
  (export make-dto srfi-69-dto
          make-alist-dto eqv-alist-dto equal-alist-dto
          mapping-dto hash-mapping-dto))
