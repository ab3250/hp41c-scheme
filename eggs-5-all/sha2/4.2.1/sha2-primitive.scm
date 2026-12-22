;;;; sha2-primitive.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(module sha2-primitive ()

(import scheme
  (chicken module))
(import sha256-primitive sha384-primitive sha512-primitive)
(reexport sha256-primitive sha384-primitive sha512-primitive)

) ;module sha2-primitive
