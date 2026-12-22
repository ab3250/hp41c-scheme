;;;; run.scm -*- Scheme -*-

(import (test-utils run))
(runid '*csc-excl-options* '("-no-lambda-info"))
(run-tests-for "srfi-101")
