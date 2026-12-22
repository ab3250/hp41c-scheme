(define-library (phosphate RFC8259)
  (import (scheme base) (scheme case-lambda) (scheme write)
          (srfi 225)
          (phosphate))
  (cond-expand
   (chicken-5 (import utf8))
   (else))
  (export whitespace/p true/p false/p null/p
          number/p start-number/p delimits-number/p
          string/p as-string/p unescaped/p UTF16/p
          object/p object-dict/p object*/p
          array/p array*/p
          RFC8259/p)
  (include "RFC8259.scm"))