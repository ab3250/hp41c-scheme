;;;; format-synch.scm
;;;; Kon Lovett, Jan '18

(module format-synch

(;export
  format)

(import scheme
  (rename format (format egg-format))
  (only synch-dynexn synchronized-procedure))

(define format (synchronized-procedure egg-format))

) ;format-synch
