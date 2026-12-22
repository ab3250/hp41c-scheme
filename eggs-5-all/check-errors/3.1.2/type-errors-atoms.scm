;;;; type-errors-atoms.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(module type-errors-atoms ()

(import (chicken module))			; for `export' & `reexport'

(import type-errors-numbers)
(reexport type-errors-numbers)

(export
  error-symbol
  error-keyword
  error-char
  error-boolean)

(import (chicken base))			; for `include'

(include "type-errors-atoms.impl.scm")

) ;module type-errors-atoms
