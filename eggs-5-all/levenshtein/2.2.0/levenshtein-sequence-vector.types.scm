;;;; levenshtein-sequence-vector.types.scm -*- Scheme -*-

(define-type sequence (or vector list string (struct shared-vector)))
(include "levenshtein-sequence-interface.types")
