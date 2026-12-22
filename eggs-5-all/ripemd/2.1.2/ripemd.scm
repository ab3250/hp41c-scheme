;;;; ripemd.scm  -*- Scheme -*-
;;;; Kon Lovett, Sep '21
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Aug '10
;;;; Kon Lovett, Jan '06

(module ripemd ()

(import scheme
  (chicken module))
(import ripemd128-primitive ripemd160-primitive)
(reexport ripemd128-primitive ripemd160-primitive)

) ;module ripemd
