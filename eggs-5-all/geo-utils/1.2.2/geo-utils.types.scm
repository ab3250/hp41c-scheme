;;;; geo-utils.types.scm  -*- Scheme -*-

(define-type real (or integer ratnum float))

(define-type geopoint (struct geopoint))

(define-type geobox (struct geobox))

(define-type geopolygon (vector-of geopoint))

(define-type geoglobe (struct geoglobe))
