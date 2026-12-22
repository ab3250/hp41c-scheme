;;;; strong-test.scm

(import test)

;(import (test-utils gloss))
;(import (only (chicken format) format))

(import (srfi 69 hash) (srfi 69 strong))
(import (chicken fixnum) (chicken platform) (chicken random) (chicken sort))

;;

(test-begin "SRFI 69 Strong")

(include-relative "hash-table-tests-incl")

(test-end "SRFI 69 Strong")

;;;

(test-exit)
