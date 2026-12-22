;;;; slib-arraymap-test.scm
;;;; Kon Lovett, Mar '20

(import test)

(test-begin "Arraymap (SLIB)")

(import slib-arraymap)

(import (chicken base))
(import (chicken type))
(import (srfi 63))

;;

(test-assert "TBD array-map!" array-map!)
(test-assert "TBD array-map" array-map)
(test-assert "TBD array-for-each" array-for-each)
(test-assert "TBD array-indexes" array-indexes)
(test-assert "TBD array-index-for-each" array-index-for-each)
(test-assert "TBD array-index-map!" array-index-map!)
(test-assert "TBD array:copy!" array:copy!)
(test-assert "TBD array-copy" array-copy)

;;

(test-end "Arraymap (SLIB)")

(test-exit)
