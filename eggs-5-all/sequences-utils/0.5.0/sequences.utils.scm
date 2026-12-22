;;;; sequences-utils.scm  -*- Scheme -*-
;;;; Kon Lovett, Oct '22

;;Issues
;;

(module (sequences utils)

(;export
  ;DEPRECATED
  randoms
  sample)

(import scheme)
(import (chicken base))
(import (chicken module))
(import (chicken fixnum))
(import (chicken type))

(import (sequences utils misc) (sequences utils sort) (sequences utils sample))
(reexport (sequences utils misc) (sequences utils sort) (sequences utils sample))

(: randoms (deprecated random-integers))
(define (randoms cnt #!optional (end most-positive-fixnum) (low 0) (dups? #f))
  (random-integers '() cnt end low dups?) )

(: sample (deprecated random-sample))
(define sample random-sample)

) ;module (sequences utils)
