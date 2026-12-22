;; TODO: modularize on (chalk <ext>)
(module chalk-bin ()
  (import scheme
          (prefix (chicken base) chx:)
          (prefix (chicken process-context) chx:)
          (prefix (chicken format) chx:)
          (prefix (chicken file) chx:)
          (prefix (chicken pathname) chx:)
          (prefix getopt-long getopt:)
          (only (chicken base) when unless)
          (prefix (chalk svnwiki) svnwiki:)
          (prefix (chalk org) org:)
          (prefix (chalk markdown) markdown:)
          (prefix (srfi 1) srfi-1:))


  (cond-expand
    (chicken-5 (import (only (chicken base) parameterize)))
    (else (import (only (scheme base) parameterize))))


  (define grammar
    '((help "Print usage"
            (required #f)
            (single-char #\h))
      (output "Write out to file. Repeateable, extension determines format."
              (required #f)
              (single-char #\o)
              (value (required FILE)))
      (ignore-egg "Ignore .egg file"
                  (required #f)
                  (single-char #\i))
      (def-heading "Generate a heading for each definition"
        (required #f)
        (single-char #\d)
        (value (optional LEVEL)))
      (ignore-release "Ignore .release-info file"
                      (required #f)
                      (single-char #\r))
      (no-toc "Don't add a toc"
              (required #f)
              (single-char #\n))
      (email "Include EMAIL with maintainer"
             (required #f)
             (single-char #\e)
             (value (required EMAIL)))
      (head "File to add to beginning of documentation"
            (required #f)
            (single-char #\H)
            (value (required FILE)))
      (prologue "File to add after synopsis"
                (required #f)
                (single-char #\P)
                (value (required FILE)))
      (epilogue "File to add before maintainer info"
                (required #f)
                (single-char #\E)
                (value (required FILE)))
      (tail "File to add to end of documentation"
            (required #f)
            (single-char #\T)
            (value (required FILE)))
      (no-license "Don't insert a license file"
                  (required #f)
                  (single-char #\L))
      (license "File to use as license (defaults to LICENSE if unspecified)"
               (required #f)
               (single-char #\l)
               (value (required FILE)))))

  (define (print-usage #!optional (code 0))
    (chx:printf "Usage: chalk [OPTION]... [FILE]...\n")
    (chx:printf (getopt:usage grammar))
    (chx:exit code))

  (define (main args)
    (define pargs
      (getopt:getopt-long
       (chx:command-line-arguments) grammar
       #:unknown-option-handler (lambda (c)
                                  (print-usage 1))))

    (define input-files (chx:alist-ref '@ pargs))

    (when (chx:alist-ref 'help pargs)
      (print-usage))
    (define markdown-files
      (srfi-1:filter-map
       (lambda (kv)
         (and (eqv? (car kv) 'output)
              (equal? (chx:pathname-extension (cdr kv)) "md")
              (cdr kv)))
       pargs))
    (define org-files
      (srfi-1:filter-map
       (lambda (kv)
         (and (eqv? (car kv) 'output)
              (equal? (chx:pathname-extension (cdr kv)) "org")
              (cdr kv)))
       pargs))
    (define svnwiki-files
      (srfi-1:filter-map
       (lambda (kv)
         (and (eqv? (car kv) 'output)
              (equal? (chx:pathname-extension (cdr kv)) "svnwiki")
              (cdr kv)))
       pargs))

    (define svnwiki (chx:alist-ref 'svnwiki pargs))
    (define license (chx:alist-ref 'license pargs))
    (define no-license (chx:alist-ref 'no-license pargs))
    (define head (chx:alist-ref 'head pargs))
    (define tail (chx:alist-ref 'tail pargs))
    (define prologue (chx:alist-ref 'prologue pargs))
    (define epilogue (chx:alist-ref 'epilogue pargs))
    (define egg-file (car (chx:glob "*.egg")))
    (define egg-name (and egg-file (chx:pathname-file egg-file)))
    (define release-file (and egg-name (chx:make-pathname #f egg-name "release-info")))
    (define ignore-egg (chx:alist-ref 'ignore-egg pargs))
    (define no-toc (chx:alist-ref 'no-toc pargs))
    (define ignore-release (chx:alist-ref 'ignore-release pargs))
    (define email (chx:alist-ref 'email pargs))
    (define definition-headings
      (let ((specified (chx:alist-ref 'def-heading pargs)))
        (cond ((eqv? #t specified)
               2)
              (specified (string->number specified))
              (else #f))))

    (define generate-args
      (list #:input-files input-files
            #:module-headers #t
            #:prologue prologue
            #:epilogue epilogue
            #:head head
            #:tail tail
            #:egg-file egg-file
            #:ignore-egg ignore-egg
            #:release-info release-file
            #:ignore-release ignore-release
            #:maintainer-email email
            #:toc (not no-toc)
            #:license-file (or license "LICENSE")
            #:no-license no-license
            #:definition-headings definition-headings))

    (when (null? svnwiki-files)
      (apply svnwiki:generate-docs generate-args))

    (unless (null? markdown-files)
      (for-each
       (lambda (file)
         (call-with-output-file file
           (lambda (port)
             (parameterize ((current-output-port port))
               (apply markdown:generate-docs generate-args)))))
       markdown-files))

    (unless (null? org-files)
      (for-each
       (lambda (file)
         (call-with-output-file file
           (lambda (port)
             (parameterize ((current-output-port port))
               (apply org:generate-docs generate-args)))))
       org-files))

    (unless (null? svnwiki-files)
      (for-each
       (lambda (file)
         (call-with-output-file file
           (lambda (port)
             (parameterize ((current-output-port port))
               (apply svnwiki:generate-docs generate-args)))))
       svnwiki-files)))

  (main (chx:command-line-arguments)))
