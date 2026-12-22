(module chalk ()
  (import scheme
          chicken.read-syntax
          (chicken port))

  (cond-expand
    (chicken-5 (import (chicken base)))
    (else (import (scheme base))))

  (define original-read-table (copy-read-table (current-read-table)))

  (set-read-syntax! #\@
    (lambda (in)
      (cond ((equal? (peek-char in) #\()
             (read in)
             (values))
            (else
             (parameterize ((current-read-table original-read-table))
               (call-with-input-string
                "@"
                (lambda (p)
                  (read (make-concatenated-port p in))))))))))
