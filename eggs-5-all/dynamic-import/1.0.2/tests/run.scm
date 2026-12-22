;;;; run.scm -*- Scheme -*-

(import (test-utils run))
(run-tests-for "dynamic-import")
(runid '*csc-excl-options* '("-no-lambda-info"))
