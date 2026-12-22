;;;; comma-list-utils.scm  -*- scheme -*-
;;;; Kon Lovett, Jan '21

(module comma-list-utils ()

(import scheme)
(import (chicken module))
(import (chicken type))

(import (list-utils comma))
(reexport (list-utils comma))

#| ;FIXME don't work
(: list->comma-string (deprecated list->comma-string))
(: comma-string->list (deprecated comma-string->list))
(: list-comma-join (deprecated list-comma-join))
(: make-comma-string (deprecated make-comma-string))
|#

) ;module comma-list-utils
