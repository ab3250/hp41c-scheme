;;;; format-synch.scm
;;;; Kon Lovett, Jan '18

(module format-synch

(;export
  format)

(import
  scheme
	(rename format (format CL:format))
	(only synch-dynexn synchronized-procedure))

(define format (synchronized-procedure CL:format))

) ;format-synch
