;;; module wrapper for csm

(module main ()

(import scheme (except (chicken base) join))
(include "csm.scm")

)
