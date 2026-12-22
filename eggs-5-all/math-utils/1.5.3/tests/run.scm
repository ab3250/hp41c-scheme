;;;; run.scm  -*- Scheme -*-

(define TESTS-ORDERED '(
  "math-utils-test"
  "math-utils-vector-test"
))

(import (test-utils run))
(runid '*test-order* (test-list-order< TESTS-ORDERED))
(run-tests-for "math-utils")
