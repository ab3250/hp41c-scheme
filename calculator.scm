;;;; calculator.scm -- start the terminal calculator (make run)
;;;; hp41c-scheme v1.0.0 -- made by Claude AI
;;;
;;; Options: --dir FOLDER, --help, and function files to load.

(import (scheme base)
        (scheme process-context)
        (hp41 terminal))

(run-terminal (cdr (command-line)))
