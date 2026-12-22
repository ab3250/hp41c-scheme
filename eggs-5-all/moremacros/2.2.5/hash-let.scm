;;;; hash-let.scm  -*- Scheme -*-
;;;; Kon Lovett, Aug '18
;;;; Kon Lovett, Aug '10

(module hash-let

(;export
  hash-let)

(import scheme)
(import (chicken base))
(import (srfi 69))
(import moremacros)

;;

(define-reference-let hash-let hash-table-ref/default)

) ;module hash-let
