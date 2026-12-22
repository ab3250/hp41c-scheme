(foreign-declare "#include <windows.h>")

(define get-nanosecs)
(let ((%factor 0.0))

  (define %calc-freq (foreign-lambda* double ()
    "LARGE_INTEGER li;"
    "if( !QueryPerformanceFrequency( &li ) ) return( -1.0 );"
    "return( ((double) li.QuadPart) );"))

  (define %calc-time (foreign-lambda* double ()
    "LARGE_INTEGER li;"
    "if( !QueryPerformanceCounter( &li ) ) return( -1.0 );"
    "return( ((double) li.QuadPart) );"))

  (define (%calc-factor) (/ (%calc-freq) 1e9))

  (set! get-nanosecs (lambda () (* (%calc-time) %factor)))

  ;we immediatly determine the factor
  ;it should not change as long as the machine runs
  (set! %factor (%calc-factor))
  (unless (positive? %factor)
    (error 'get-nanosecs "cannot determine scale factor" %factor) ) )
