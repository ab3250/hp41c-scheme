;;;; string-interpolation.scm -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Sep '17

(module string-interpolation (string-interpolate)

(import scheme)
(import (chicken base))
(import (chicken platform))
(import string-interpolation-syntax)
(import string-interpolator)

(set-sharp-string-interpolation-syntax string-interpolate)

(register-feature! 'string-interpolation)

) ;string-interpolation
