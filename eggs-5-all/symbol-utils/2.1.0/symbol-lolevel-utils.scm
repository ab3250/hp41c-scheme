;;;; symbol-lolevel-utils.scm  -*- Scheme -*-
;;;; Kon Lovett, Mar '20
;;;; Kon Lovett, Jul '18

(declare
  (bound-to-procedure ##sys#intern-symbol))

(module symbol-lolevel-utils

(;export
  interned-symbol?)

(import scheme)
(import (chicken type))
(import (only type-checks check-symbol))

(: interned-symbol? (symbol --> boolean))
;
(define (interned-symbol? sym)
  (##sys#interned-symbol? (check-symbol 'interned-symbol? sym)) )

) ;module symbol-lolevel-utils
