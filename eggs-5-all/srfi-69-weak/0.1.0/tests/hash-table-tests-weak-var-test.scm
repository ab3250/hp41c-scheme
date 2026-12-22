;;;; hash-table-tests.scm

(import test)

;(import (test-utils gloss))
;(import (only (chicken format) format))

(import (srfi 69 hash) (srfi 69 weak var))
(import (chicken fixnum) (chicken random) (chicken sort))

;;

(test-begin "SRFI 69 (Weak Var)")

(include-relative "hash-table-tests-incl")

(test-end "SRFI 69 (Weak Var)")

;;;

(test-exit)
