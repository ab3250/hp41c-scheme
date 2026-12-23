;;;; window.scm -- start the calculator window (make window)
;;;; hp41c-scheme v1.2.0 -- made by Claude AI
;;;
;;; Options: --dir FOLDER, --help, and function files to load.

(import (scheme base)
        (scheme process-context)
        (hp41 window))

(run-window (cdr (command-line)))
