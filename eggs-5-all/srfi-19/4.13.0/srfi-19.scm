;;;; srfi-19.scm  -*- Scheme -*-

(module srfi-19 ()

(import scheme)
(import (chicken module))
(import (only (chicken platform) register-feature!))
(import srfi-19-core)
(import srfi-19-io)
(import srfi-19-literals)
(import (srfi-19-date adjust))

#|
(include-relative "srfi-19-core.types")
(include-relative "srfi-19-io.types")
(include-relative "srfi-19-literals.types")
|#

(reexport srfi-19-core)
(reexport srfi-19-io)
(reexport srfi-19-literals)
(reexport (srfi-19-date adjust))

;;;

(register-feature! 'srfi-19)

) ;module srfi-19
