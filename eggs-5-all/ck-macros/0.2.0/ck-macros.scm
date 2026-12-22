
(module ck-macros *
  (import scheme)
  (cond-expand
    (chicken-4
     (import chicken))
    (chicken-5
     (import (chicken base)
             (chicken syntax))))

  (include "lib/portable.scm")

  (begin-for-syntax
   (cond-expand
     (chicken-4 (import chicken))
     (else (begin)))
   (include "lib/ck-wrapper.scm"))

  (include "lib/wrappers-r5rs.scm"))
