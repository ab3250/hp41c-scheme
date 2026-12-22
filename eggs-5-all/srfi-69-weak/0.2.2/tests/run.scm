;;;; run.scm -*- Scheme -*-

(import (test-utils run))
(runid 'test-excl-names '("strong"))
(run-tests-for "srfi-69-weak")
