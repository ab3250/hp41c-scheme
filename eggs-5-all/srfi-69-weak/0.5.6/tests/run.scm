;;;; run.scm -*- Scheme -*-

(import (test-utils run))
;strong is not built
;(runid 'test-excl-names '("strong"))
(run-tests-for "srfi-69-weak")
