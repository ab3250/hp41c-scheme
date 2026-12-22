;;;; sha2-api.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(module sha2-api ()

(import scheme
  (chicken module))
(import sha256-api sha384-api sha512-api)
(reexport sha256-api sha384-api sha512-api)

) ;module sha2-api
