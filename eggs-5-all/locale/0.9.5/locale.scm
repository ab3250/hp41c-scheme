;;;; locale.scm
;;;; Kon Lovett, Sep '21
;;;; Kon Lovett, Mar '19
;;;; Kon Lovett, May '06

;; Issues
;;
;; - Only Posix for now.

(module locale ()

(import scheme (chicken module))

(import locale-builtin)
(import locale-posix)
(import locale-categories)
(import locale-components)
(import locale-timezone)
(import locale-current)

(reexport locale-builtin)
(reexport locale-posix)
(reexport locale-categories)
(reexport locale-components)
(reexport locale-timezone)
(reexport locale-current)

) ;module locale
