;;;; check-errors.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Jun '17
;;;; Kon Lovett, Dec '12

(module check-errors ()

(import scheme)
(import (chicken module))
(import (chicken foreign))

(import type-checks type-errors srfi-4-checks srfi-4-errors)
(reexport type-checks type-errors srfi-4-checks srfi-4-errors)

) ;module check-errors
