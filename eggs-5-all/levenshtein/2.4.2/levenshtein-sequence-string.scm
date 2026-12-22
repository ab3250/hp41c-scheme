;;;; levenshtein-sequence-string.scm -*- Scheme -*-
;;;; Kon Lovett, Mar '20
;;;; Kon Lovett, Apr '12
;;;; Kon Lovett, May '06

(include-relative "levenshtein-sequence-interface")

(module levenshtein-sequence-string SEQUENCE-OPER

(import scheme)
(import (chicken module))

(import levenshtein-sequence-utf8)
(reexport levenshtein-sequence-utf8)

) ;module levenshtein-sequence-string
