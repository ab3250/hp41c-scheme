;;;; run-ident.scm -*- Scheme -*-

(define EGG-NAME "F-operator")
(define *csi-options* '())
(define *csi-excl-options* '())
(define *csc-options* '())
;no `test-error' w/
(define *csc-excl-options* '("-unsafe"))
;ignore for now
(define *test-excl-names* '(
  ;"bshift-breset+range"
  ;"shift-reset"
  ;"reflect-reify"
  ;"generalized-opers"
  ;"delimited-control"
  ))
(define *test-order* string<?)
