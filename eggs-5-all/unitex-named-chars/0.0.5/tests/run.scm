;;;; run.scm  -*- Scheme -*-

(import (test-utils run))
(runid '*csc-options* '("-X" "unitex-named-chars"))
(run-tests-for "unitex-named-chars")
