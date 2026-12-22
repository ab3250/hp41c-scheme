;;;; run.scm -*- Scheme -*-

(import (test-utils run))
#;
(runid '*test-excl-names* '(
  ;"bshift-breset+range"
  ;"shift-reset"
  ;"reflect-reify"
  ;"generalized-opers"
  ;"delimited-control"
  ))
(run-tests-for "F-operator")
