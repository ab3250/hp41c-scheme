(import (chalk functor))

(module (chalk markdown backend) (print-title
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

    (define (svnwiki-sxml->markdown sxml port)
      (match sxml
        (('p rest ...)
         (for-each (lambda (s)
                     (svnwiki-sxml->markdown s port))
                   rest))
        (('tt code)
         (display "`" port)
         (display code port)
         (display "`" port))
        (('b rest ...)
         (display "**" port)
         (for-each (lambda (s)
                     (svnwiki-sxml->markdown s port))
                   rest)
         (display "**" port))
        (('i rest ...)
         (display "*" port)
         (for-each (lambda (s)
                     (svnwiki-sxml->markdown s port))
                   rest)
         (display "*" port))
        (('int-link uri text)
         (chx:fprintf port "[https://wiki.call-cc.org/~a](~a)" uri text))
        (('link uri text)
         (chx:fprintf port "[~a](~a)" text uri))
        (('link uri)
         (chx:fprintf port "<~a>" uri))
        ((? string? string)
         (display string port))
        ((a . b)
         (svnwiki-sxml->markdown a port)
         (svnwiki-sxml->markdown b port))
        (() #f)))


    (define (unwiki thing)
      (if (string? thing)
          (chx:call-with-output-string
           (lambda (out)
             (svnwiki-sxml->markdown
              (chx:call-with-input-string
               (chx:->string thing)
               svnwiki->sxml)
              out)))
          thing))

    (define (print-backend-head) #f)
    (define (print-backend-tail) #f)

    (define (print-title title #!optional (level 0))
      (display (string-append (make-string (+ 1 level) #\#) " "))
      (display (unwiki title))
      (display "\n\n"))


    (define (print-table rows header)
      (display
       (string-append "|"
                      (chx:string-intersperse
                       (map chx:->string
                            (or header
                                (srfi-1:make-list (length (car rows)) " ")))
                       "|")
                      "|"))
      (newline)
      (display
       (string-append "|"
                      (chx:string-intersperse
                       (srfi-1:make-list (length header)  "-")
                       "|")
                      "|"))
      (newline)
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
          (chx:printf "~a. ~a\n" index (unwiki item))
          (chx:printf "- ~a\n" (unwiki item))))

    (define (print-deflist alist)
      (for-each
       (lambda (element)
         (let ((term (unwiki (car element)))
               (def (cdr element)))
           (chx:printf "- **~a**~a\n"
                           term
                           (if (null? def)
                               ""
                               (string-append ": " (unwiki (car def)))))))
       alist)
      (newline))

    (define (print-script segments #!key highlight pre post)
      (if pre (print-paragraph pre))
      (chx:printf "```~a\n"
                      (if highlight
                          (chx:sprintf "~a" highlight)
                          ""))
      (for-each (lambda (s)
                  (chx:printf "~a\n" s))
                segments)
      (chx:printf "```\n\n")
      (if post (print-paragraph post)))

    (define (print-signature type sig #!key to heading)
      (when heading
        (print-title
         (chx:sprintf "`~s`"
                          (if (list? sig)
                              (car sig)
                              sig))
         heading))
      (chx:printf "```\n[~a] ~?~a\n```\n" type
                  (if (string? sig) "~a" "~s")
                  (list sig)
                  (if to
                      (chx:sprintf " → ~a" to)
                      "")))

    (define (print-paragraph paragraph)
      (chx:printf "~a\n\n" (unwiki paragraph)))

    (define (print-auto-toc)
      ;; (chx:printf "#+TOC: headlines\n")
      ;;
      ;; Org-mode actually already automatically generates a toc on export
      #f)

    (define (print-block string)
      (display "```")
      (display string)
      (display "```")
      (newline)
      (newline))))

(module (chalk markdown) = (chalk.functor chalk.markdown.backend))
