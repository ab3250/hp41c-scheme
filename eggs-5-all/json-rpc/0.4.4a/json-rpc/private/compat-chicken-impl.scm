(define scheme->json-string
  (make-parameter json->string))

(define (write-string-standard str #!optional port)
  (utf8#write-string str #f port))

(define json-read read-json)
