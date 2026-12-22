(module sxpath
  (sxpath if-sxpath car-sxpath if-car-sxpath sxml:id-alist)

(import scheme (only (chicken base) include and-let*)
        sxpath-lolevel txpath)

(include "chicken/common.scm")
(include "sxml-tools/sxpath.scm")
)
