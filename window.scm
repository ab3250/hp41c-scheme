;;;; window.scm -- start the calculator window (make window)
;;;; hp41c-scheme v0.8.0 -- made by Claude AI
;;;
;;; Function files named on the command line are loaded first.

(import (scheme base)
        (scheme process-context)
        (hp41 window))

(run-window (cdr (command-line)))
