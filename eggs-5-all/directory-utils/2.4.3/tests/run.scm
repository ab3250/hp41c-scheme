;;;; run.scm -*- Scheme -*-

(import (test-utils run))
(runid '*csc-excl-options* '("-unsafe"))
(run-tests-for "directory-utils")
