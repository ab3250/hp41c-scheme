;;;; run.scm  -*- Scheme -*-

(define TESTS-ORDERED '(
  "math-utils-vector-test"
  "math-utils-test"
))

(import (test-utils run))
(runid '*test-order* (test-list-order< TESTS-ORDERED))
(run-tests-for "math-utils")
