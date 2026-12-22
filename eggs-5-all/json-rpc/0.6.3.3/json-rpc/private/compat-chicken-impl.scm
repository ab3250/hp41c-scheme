(cond-expand
  (chicken-6 (define write-string-standard write-string))
  (chicken-5 (define (write-string-standard str #!optional port)
               (utf8#write-string str #f port))))
