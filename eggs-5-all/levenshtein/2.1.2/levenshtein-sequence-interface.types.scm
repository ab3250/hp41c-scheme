;;;; levenshtein-sequence-interface.types.scm -*- Scheme -*-
;;;; Kon Lovett, Aug '20

;; Include File

(: check-sequence (symbol * #!optional (or symbol string) -> sequence))
(: sequence-length (sequence --> number))
(: sequence-prefix-length (procedure sequence sequence #!rest sequence --> number))
(: sequence-suffix-length (procedure sequence sequence #!rest sequence --> number))
(: sequence-for-each (procedure sequence #!rest sequence -> number))
(: subsequence/shared (sequence number #!optional number -> sequence))
