;;;;

(module current-nanoseconds

(;export
  ;special
  current-flnanoseconds
  ;
  current-nanoseconds
  current-microseconds)

(import scheme
  (chicken base)
  (chicken type)
  (chicken foreign))

(: current-flnanoseconds (-> float))

(: current-nanoseconds (-> integer))
(: current-microseconds (-> integer))

;NOTE platforms have different epochs (macOS & Unix: ~311 days)
;however these timings are not treated as a calendar time

(: get-nanosecs (-> integer))
(cond-expand
  (macosx
    (include "macosx") )
  (unix
    (include "unix") )
  (windows
    (include "windows") )
  (else
    (error "unsupported platform") ) )

(cond-expand
  (reliable-time
    (define-syntax current-flnanoseconds
      (syntax-rules ()
        ((_) (exact->inexact (current-nanoseconds))) ) ) )
  (else
    #|
    (import (chicken module))
    (export $warn-unreliable-time)

    (: $warn-unreliable-time (-> void))
    (define ($warn-unreliable-time)
      (warning 'current-nanoseconds "cannot retrieve time reliably") )
    |#
    (define-syntax current-flnanoseconds
      (syntax-rules ()
        ((_)
          (let loop ((ns (current-nanoseconds)))
            (when (negative? ns)
              #;($warn-unreliable-time)
              (loop (current-nanoseconds)))
            (exact->inexact ns) ) ) ) ) ) )

(define current-nanoseconds get-nanosecs)

(define (current-microseconds) (round (/ (current-nanoseconds) #e1e3)))

) ;module current-nanoseconds
