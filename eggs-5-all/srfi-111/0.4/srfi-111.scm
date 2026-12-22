;;;; srfi-111.scm  -*- Scheme -*-
;;;; Kon Lovett, Mar '21

(module srfi-111 ()

(import scheme
  (chicken module)
  (only (chicken platform) register-feature!)
  (only box-core box? make-box-mutable make-box-immutable box-ref box-set!))

(reexport
  (only box-core box?)
  (rename box-core
    (make-box-mutable box) (make-box-immutable immutable-box)
    (box-ref unbox) (box-set! set-box!)))

(register-feature! 'srfi-111)

) ;module srfi-111
