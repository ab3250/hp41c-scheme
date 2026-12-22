;;;; geo-earth.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Jan '18

(module geo-earth

(;export
  ;
  *earth-flattening*
  *earth-radius-miles* *earth-radius-kilometers*
  ;
  make-earth)

(import scheme)
(import (chicken base))
(import (chicken type))
(import geo-globe)

(include "geo-constants")

;;;

(define *earth-flattening* EARTH-FLATTENING)

(define *earth-radius-miles* EARTH-RADIUS-MILES)
(define *earth-radius-kilometers* EARTH-RADIUS-KILOMETERS)

;;

(define-type geopoint (struct geopoint))

(define-type globe (struct globe))

;;

(: make-earth (--> globe))
;
(define (make-earth)
  (make-globe EARTH-RADIUS-KILOMETERS EARTH-FLATTENING) )

) ;module geo-earth
