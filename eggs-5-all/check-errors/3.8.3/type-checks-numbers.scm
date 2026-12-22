;;;; type-checks-numbers.scm  -*- Scheme -*-
;;;; Kon Lovett, Jun '18

(module type-checks-numbers ()

(import scheme)
(import (chicken base))
(import (chicken module))
(import (chicken type))

(import (type-checks-numbers interval))
(reexport (type-checks-numbers interval))

(import (type-checks-numbers scheme))
(reexport (type-checks-numbers scheme))

(import (type-checks-numbers number))
(reexport (type-checks-numbers number))

(import (type-checks-numbers fixnum))
(reexport (type-checks-numbers fixnum))

(import (type-checks-numbers integer))
(reexport (type-checks-numbers integer))

(import (type-checks-numbers bignum))
(reexport (type-checks-numbers bignum))

(import (type-checks-numbers ratnum))
(reexport (type-checks-numbers ratnum))

(import (type-checks-numbers flonum))
(reexport (type-checks-numbers flonum))

(import (type-checks-numbers cplxnum))
(reexport (type-checks-numbers cplxnum))

) ;module type-checks-numbers
