;;;; run.scm -*- Scheme -*-

(import (test-utils run))
;srfi-90 is weak-var, strong is not built
(runid 'test-excl-names '("srfi-90" "strong"))
(run-tests-for "srfi-69-weak")
