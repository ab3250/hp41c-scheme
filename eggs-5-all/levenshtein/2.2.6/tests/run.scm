;;;; run.scm  -*- Scheme -*-

(import (test-utils run))
(runid '*csi-options* '("-D" "functors"))
(runid '*csc-options* '("-D" "functors"))
(run-tests-for "levenshtein")
