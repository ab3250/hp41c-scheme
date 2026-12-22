;;;; number-limits.scm
;;;; Kon Lovett, Oct '17

(module number-limits ()

(import scheme)
(cond-expand
  (chicken-4
   (import chicken foreign)
   (use float-limits int-limits))
  (chicken-5
   (import (chicken base)
           (chicken foreign)
           (chicken module)
           float-limits
           int-limits)))
(reexport float-limits int-limits)

) ;module number-limits
