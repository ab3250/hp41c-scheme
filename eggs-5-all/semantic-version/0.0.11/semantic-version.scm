;;;; semantic-version.scm  -*- Scheme -*-
;;;; Kon Lovett, Apr '21

(module semantic-version ()

(import scheme (chicken module))

(import
  (semantic-version core) (semantic-version element)
  (semantic-version compare) (semantic-version operation))
(reexport
  (semantic-version core) (semantic-version element)
  (semantic-version compare) (semantic-version operation))

) ;module semantic-version
