;;;; directory-utils.scm
;;;; Kon Lovett, Mar '24
;;;; Kon Lovett, Aug '10

;; Issues
;;
;; - Need a routine that provides filename and stat info to the fold func.
;; stat info: Posix + platform specific:
;; Windows Hidden attribute ...
;; macOS birthtime ...
;;
;; - Windows support is bit of a joke.

(module directory-utils ()

(import scheme)
(import (chicken base))
(import (chicken module))

(import (directory-utils dotted) (directory-utils checks) (directory-utils stack) (directory-utils operations))
(reexport (directory-utils dotted) (directory-utils checks) (directory-utils stack) (directory-utils operations))

#| ;types empty: missing actual defines, just imports?
(import (chicken type))
(include-relative "directory-utils.types")
(include-relative "directory-utils.checks.types")
(include-relative "directory-utils.dotted.types")
(include-relative "directory-utils.stack.types")
(include-relative "directory-utils.operations.types")
|#

) ;directory-utils
