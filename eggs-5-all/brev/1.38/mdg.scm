(module mdg ()
(import (chicken module) scheme match-generics)

(reexport
 (rename match-generics (define-dx define))
(rename scheme (define define-og))))
