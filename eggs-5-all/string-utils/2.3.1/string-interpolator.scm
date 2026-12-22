;;;; string-interpolator.scm -*- Scheme -*-
;;;; Kon Lovett, Aug '19

(declare
  (bound-to-procedure ##sys#print-to-string))

(module string-interpolator

(;export
  string-interpolate
  string-interpolate/sanity)

;reverse-list->string

(import scheme)
(import (chicken base))
(import (chicken platform))
(import (chicken type))
(import (only (chicken string) reverse-list->string))
(import (only (srfi 1) reverse!))
(import (only (srfi 13) string-concatenate-reverse))

(include "string-interpolation-body")

) ;string-interpolator
