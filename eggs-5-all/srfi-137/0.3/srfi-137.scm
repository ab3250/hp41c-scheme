(module srfi-137 (make-type)
  (import scheme)
  (import (chicken base))
  (import (chicken platform))

  (cond-expand
    (chicken-6
     (import (only (scheme base) define-record-type include))))

  (register-feature! 'srfi-137)

  (include "cowan/types.scm"))
