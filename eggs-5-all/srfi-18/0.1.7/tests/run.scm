(import (compile-file))

(load "simple-thread-test.scm")
(load "mutex-test.scm")

(print "and on...")

(compile-file "srfi-18-signal-test.scm")
(compile-file "signal-tests.scm")
