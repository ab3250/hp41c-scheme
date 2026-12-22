(define maximum-header-size 8192)

(define (string-bytes-size str)
  (bytevector-length (string->utf8 str)))

;;; Read header from in-port. Return a list of lines (strings)
(define (read-header-lines in-port)
  (let loop ((c (peek-char in-port))
             (lines '())
             (bytes-left maximum-header-size))
    (cond ((eof-object? c)
           lines)
          ((or (char=? c #\newline)
               (char=? c #\return))
           (read-char in-port)
           (loop (peek-char in-port)
                 lines
                 (- bytes-left 1)))
          ((< bytes-left 0)
           (error (format "header exceeded ~a chars" maximum-header-size)))
          ((char=? c #\C)
           (let ((line (read-line-delimited in-port bytes-left)))
             (loop (peek-char in-port)
                   (append lines (list line))
                   (- bytes-left (string-bytes-size line)))))
          (else lines))))

;;; Parse list of header lines into an alist (string -> string) with
;;; header field names as keys
(define (parse-header-lines lines)
  (map (lambda (line)
         (let ((parts (string-tokenize line
                                       (char-set-complement
                                        (char-set #\space
                                                  #\:
                                                  #\newline
                                                  #\return)))))
           (cond ((not (= (length parts) 2))
                  (write-log 'error
                             (format "ill-formed header line ~s" line))
                  (error 'ill-formed-header))
                 (else
                  (cons (car parts) (cadr parts))))))
       lines))

(define (lsp-read in-port)
  (let* ((header-lines (read-header-lines in-port))
         (header (parse-header-lines header-lines))
         (content-length-str (alist-ref "Content-Length" header equal?))
         (content-length (and content-length-str (string->number
                                                  content-length-str))))
    (cond ((or (null? header-lines) (not content-length)) #f)
          (else
           (call-with-input-string
               (read-utf8-delimited content-length in-port)
             json-read)))))

(define (lsp-write scm . args)
  (define str (call-with-output-string (lambda (p)
                                         (json-write scm p))))
  (define port
    (if (not (null? args))
        (car args)
        (current-output-port)))
  (write-string-standard (format "Content-Length: ~a\r\n\r\n"
                                 (+ 4 (string-bytes-size str)))
                         port)
  (write-string-standard str port)
  (write-string-standard "\r\n\r\n" port)
  (flush-output-port port))
