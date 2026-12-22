(import (chalk functor))

(module (chalk org backend) (print-title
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
          (prefix (chicken irregex) chx:)
          (prefix (chicken string) chx:)
          (only (chicken base) when include error)
          (prefix (srfi 1) srfi-1:)
          svnwiki-sxml
          matchable)

  (begin

    (define (svnwiki-sxml->org sxml port)
      (match sxml
        (('p rest ...)
         (for-each (lambda (s)
                     (svnwiki-sxml->org s port))
                   rest))
        (('tt code)
         (display "~" port)
         (display code port)
         (display "~" port))
        (('b rest ...)
         (display "*")
         (for-each (lambda (s)
                     (svnwiki-sxml->org s port))
                   rest)
         (display "*"))
        (('i rest ...)
         (display "/")
         (for-each (lambda (s)
                     (svnwiki-sxml->org s port))
                   rest)
         (display "/"))
        (('int-link uri text)
         (chx:fprintf port "[[https://wiki.call-cc.org/~a][~a]]" uri text))
        (('link uri text)
         (chx:fprintf port "[[~a][~a]]" uri text))
        (('link uri)
         (chx:fprintf port "[[~a]]" uri))
        ((? string? string)
         (display string port))
        ((a . b)
         (svnwiki-sxml->org a port)
         (svnwiki-sxml->org b port))
        (() #f)))

    (define (replace-svnwiki-syntax string)
      (chx:call-with-output-string
       (lambda (out)
         (svnwiki-sxml->org
          (chx:call-with-input-string string svnwiki->sxml)
          out))))

    (define (print-backend-head) #f)
    (define (print-backend-tail) #f)

    (define (print-title title #!optional (level 0))
      (if (zero? level)
          (display (string-append "#+TITLE:"))
          (display (string-append (make-string level #\*) " ")))
      (display title)
      (display "\n\n"))


    (define (print-table rows header)
      (when header
        (display
         (string-append "|"
                        (chx:string-intersperse
                         (map chx:->string header)
                         "|")
                        "|"))
        (newline)
        (display
         (string-append "|"
                        (chx:string-intersperse
                         (srfi-1:make-list (length header)  "-")
                         "|")
                        "|"))
        (newline))
      (map
       (lambda (row)
         (display
          (string-append "|"
                         (chx:string-intersperse
                          (map chx:->string row)
                          "|")
                         "|"))
         (newline))
       rows))

    (define (print-list-item item depth index)
      (display (make-string (* depth 2) #\space))
      (if index
          (chx:printf "~a. ~a\n" index item)
          (chx:printf "- ~a\n" item)))

    (define (print-deflist alist)
      (for-each
       (lambda (element)
         (let ((term (car element))
               (def (cdr element)))
           (chx:printf "- ~a ::~a\n"
                           term
                           (if (null? def)
                               ""
                               (string-append " " (car def))))))
       alist)
      (newline))

    (define (print-script segments #!key highlight pre post)
      (if pre (print-paragraph pre))
      (chx:printf "#+begin_src~a\n"
                      (if highlight
                          (chx:sprintf " ~a" highlight)
                          ""))
      (for-each (lambda (s)
                  (chx:printf "~a\n" s))
                segments)
      (chx:printf "#+end_src\n\n")
      (if post (print-paragraph post)))

    (define (print-signature type sig #!key to heading)
      (when heading
        (print-title
         (chx:sprintf "~~~s~~"
                          (if (list? sig)
                              (car sig)
                              sig))
         heading))
      (chx:printf ": [~a] ~?~a\n" type
                  (if (string? sig) "~a" "~s")
                  (list sig)
                  (if to
                      (chx:sprintf " → ~a" to)
                      "")))

    (define (print-paragraph paragraph)
      (chx:printf "~a\n\n" (replace-svnwiki-syntax paragraph)))

    (define (print-auto-toc)
      ;; (chx:printf "#+TOC: headlines\n")
      #f)

    (define (print-block string)
      (chx:call-with-input-string string
                                      (lambda (port)
                                        (let loop ((line (chx:read-line port)))
                                          (if (eof-object? line)
                                              #f
                                              (begin
                                                (chx:printf ": ~a \n" line)
                                                (loop (chx:read-line port))))))))))

(module (chalk org) = (chalk.functor chalk.org.backend))
