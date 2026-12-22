;;;; calculator.scm -- start the terminal calculator (make run)
;;;; hp41c-scheme v0.4.0 -- made by Claude AI
;;;
;;; Function files named on the command line are loaded first.

(import (scheme base)
        (scheme process-context)
        (hp41 terminal))

(run-terminal (cdr (command-line)))
