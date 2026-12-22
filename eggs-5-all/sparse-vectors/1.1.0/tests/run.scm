;;;; run.scm  -*- Scheme -*-

(import (test-utils run))
;redundant
(runid '*test-excl-names* '("original-run"))
(run-tests-for "sparse-vectors")
