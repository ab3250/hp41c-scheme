;;;; blob-hexadecimal.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Apr '11

(declare
  (bound-to-procedure
    ##sys#signal-hook))

(module blob-hexadecimal

(;export
  blob->hex)

(import scheme)
(import (chicken base))
(import (chicken fixnum))
(import (chicken blob))
(import (chicken foreign))
(import (chicken type))
(import (only to-hex blob_to_hex))
(import (only (check-errors sys) check-fixnum check-blob
  check-exact-unsigned-integer))

(define-inline (check-natural-fixnum loc obj)
  (check-exact-unsigned-integer loc (check-fixnum loc obj)) )

;;

(: blob->hex (blob #!optional fixnum (or fixnum boolean) -> string))

;;

(define (blob->hex blb #!optional (start 0) (end #f))
  (check-blob 'blob->hex blb)
  (check-natural-fixnum 'blob->hex start)
  (when end (check-natural-fixnum 'blob->hex end))
  (let ((end (or end (blob-size blb))))
    (unless (fx<= start end)
      (##sys#signal-hook
        #:bounds-error 'blob->hex "illegal subvector specification" start end))
    (let ((len (fx- end start)))
      (if (fx= 0 len)
        ""
        (let ((res (make-string (fx* len 2))))
          (blob_to_hex res blb start len)
          res ) ) ) ) )

) ;module blob-hexadecimal
