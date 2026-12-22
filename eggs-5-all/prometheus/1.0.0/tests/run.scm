(import (chicken string))
(import test
        (chicken base)
        (chicken format)
        (chicken port)
        (chicken string)
        (chicken io)
        (test)	 ;;The de-facto standard test egg
)

(include-relative "../hermes-impl.scm")
(include-relative "../prometheus-impl.scm")

(test-exit)
