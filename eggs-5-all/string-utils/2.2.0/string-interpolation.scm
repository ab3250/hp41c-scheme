;;;; string-interpolation.scm -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Sep '17

(module string-interpolation

(;export
  string-interpolate)

;reverse-list->string

(import scheme
  (chicken base)
  (only (chicken string) ->string reverse-list->string)
  (chicken type)
  (only (srfi 1) reverse!)
  (only (srfi 13) string-concatenate-reverse)
  string-interpolation-syntax)

;refs parentheses-synonyms

;;;

(include "string-interpolation-body")

;;;

(set-sharp-string-interpolation-syntax string-interpolate)

) ;string-interpolation
