(import (chalk functor))

(module (chalk svnwiki backend) (print-title
                                 print-deflist
                                 print-script
                                 print-signature
                                 print-paragraph
                                 print-auto-toc
                                 print-block
                                 print-list-item
                                 print-table
                                 print-backend-head
                                 print-backend-tail)
  (import scheme
          (prefix (chicken format) chx:)
          (prefix (chicken port) chx:)
          (prefix (chicken io) chx:)
          (prefix (chicken string) chx:)
          (only (chicken base) when))

  (begin
    (define (print-backend-head)
      "[[tags: egg]]\n")

    (define (print-backend-tail) #f)

    (define (print-title title #!optional (level 0))
      (display (string-append "==" (make-string level #\=) " "))
      (display title)
      (display "\n\n"))

    (define (print-table rows header)
      (display "<table>")
      (newline)
      (when header
        (display
         (string-append
          "<tr><th>"
          (chx:string-intersperse header "</th><th>")
          "</th></tr>"))
        (newline))
      (map
       (lambda (row)
         (display
          (string-append
           "<tr><td>"
           (chx:string-intersperse row "</td><td>")
           "</td></tr>"))
         (newline))
       rows)
      (display "</table>")
      (newline))

    (define (print-list-item item depth index)
      (display (make-string depth #\*))
      (if index
          (display "# ")
          (display "* "))
      (display item)
      (newline))

    (define (print-deflist alist)
      (for-each
       (lambda (element)
         (let ((term (car element))
               (def (cdr element)))
           (chx:printf "; ~a :~a\n"
                           term
                           (if (null? def)
                               ""
                               (string-append " " (car def))))))
       alist)
      (newline))

    (define (print-script segments #!key highlight pre post)
      (if pre (print-paragraph pre))
      (chx:printf "<enscript~a>\n"
                      (if highlight
                          (chx:sprintf " highlight=\"~a\"" highlight)
                          ""))
      (for-each (lambda (s)
                  (chx:printf "~a\n" s))
                segments)
      (chx:printf "</enscript>\n\n")
      (if post (print-paragraph post)))

    (define (print-signature type sig #!key to heading)
      (when heading
        (print-title
         (chx:sprintf "{{~s}}"
                          (if (list? sig)
                              (car sig)
                              sig))
         heading))
      (chx:printf "<~a>~?~a</~a>\n" type
                  (if (string? sig) "~a" "~s")
                  (list sig)
                      (if to
                          (chx:sprintf " → ~a" to)
                          "")
                      type))

    (define (print-paragraph paragraph)
      (chx:printf "~a\n\n" paragraph))

    (define (print-auto-toc)
      (chx:printf "[[toc:]]\n"))

    (define (print-block string)
      (chx:call-with-input-string string
                                      (lambda (port)
                                        (let loop ((line (chx:read-line port)))
                                          (if (eof-object? line)
                                              #f
                                              (begin
                                                (chx:printf " ~a \n" line)
                                                (loop (chx:read-line port))))))))))

(module (chalk svnwiki) = (chalk.functor chalk.svnwiki.backend))
