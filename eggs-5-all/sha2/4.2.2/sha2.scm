;;;; sha2.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(module sha2 ()

(import scheme
  (chicken module))
(import sha256-primitive sha384-primitive sha512-primitive)
(reexport sha256-primitive sha384-primitive sha512-primitive)

) ;module sha2
