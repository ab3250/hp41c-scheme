;;;; box.scm  -*- Scheme -*-
;;;; Kon Lovett, Apr '20

(module box

(;export
  box box? unbox set-box!
  immutable-box)

(import scheme
  (only (chicken platform) register-feature!)
  (chicken module))

(import box-core)
(reexport box-core)

(define box           make-box-mutable)
(define immutable-box make-box-immutable)
(define unbox         box-ref)
(define set-box!      box-set!)

(register-feature! 'srfi-111)

) ;module box
