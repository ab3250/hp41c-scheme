;;;;

(module current-microseconds

(;export
  current-microseconds)

(import scheme
  (chicken base)
  (chicken type)
  (chicken foreign))

(: reliable-microsecs (-> float))
(cond-expand
  (macosx
    (include "macosx") )
  ((or mingw32 cygwin)
    (include "windows") )
  (unix ;(or netbsd openbsd freebsd linux)
    (include "unix") )
  (else
    (error "unsupported platform") ) )

(define (current-microseconds) (inexact->exact (floor (reliable-microsecs))))

) ;module current-microseconds
