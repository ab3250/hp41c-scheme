(define (write-string-standard str #!optional port)
  (utf8#write-string str #f port))
