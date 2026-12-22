;;;; levenshtein-sequence-vector.types.scm -*- Scheme -*-

(define-type sequence (or vector (struct shared-vector)))
(include-relative "levenshtein-sequence-interface.types")
