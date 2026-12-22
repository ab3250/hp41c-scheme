;;;; sha2-api.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(module sha2-api ()

(import scheme
  (chicken module))

(import
  (prefix sha256-api sha256:)
  (prefix sha384-api sha384:)
  (prefix sha512-api sha512:))
(reexport
  (prefix sha256-api sha256:)
  (prefix sha384-api sha384:)
  (prefix sha512-api sha512:))
) ;module sha2-api
