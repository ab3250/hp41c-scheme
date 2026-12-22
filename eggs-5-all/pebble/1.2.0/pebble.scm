#!/usr/bin/env chicken-scheme
;; An opinionated static file generator for authoring simple websites.
;; Copyright (C) 2026 Diego A. Mundo

;; This program is free software: you can redistribute it and/or modify it
;; under the terms of version 3 of the GNU Affero General Public License as
;; published by the Free Software Foundation.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.
(module pebble ()
  (import (except (scheme base) raise)
          (except (scheme file) file-exists?)
          (scheme cxr)
          (scheme case-lambda)
          (scheme process-context)
          (scheme write)
          (scheme read)
          (except (chicken base) exit)
          (chicken port)
          (chicken file)
          (chicken file posix)
          (chicken time posix)
          (chicken pathname)
          (chicken io)
          (chicken string)
          (chicken process-context)
          (chicken process)
          (chicken tcp)
          (chicken format)
          cmark
          html-parser
          getopt-long
          matchable
          svnwiki-sxml
          (srfi 18)
          (srfi 1))

  (define (abspath path)
    ;; we actually don't want to resolve symlinks(???), so this works out...
    (normalize-pathname
     (if (absolute-pathname? path)
         path
         (make-pathname (current-directory) path))))

  (cond-expand
    ((library inotify)
     (import inotify))
    (else))

  (cond-expand
    ((library spiffy)
     (import (prefix spiffy spiffy:)))
    (else
     (define spiffy:access-log void)))

  (define pebble-source
    (make-parameter
     "./source/"
     (lambda (dir)
       (cond ((string? dir)
              (let ((dir (abspath dir)))
                (set-environment-variable!
                 "PEBBLE_SOURCE"
                 (string-chomp dir "/"))
                dir))
             (else (error "Bad pebble-source" dir))))))

  (define pebble-site
    (make-parameter
     "./site/"
     (lambda (s)
       (cond ((string? s)
              (let ((normalized (abspath s)))
                (set-environment-variable!
                 "PEBBLE_SITE"
                 (string-chomp normalized "/"))
                (cond-expand
                  ((library spiffy)
                   (spiffy:root-path normalized))
                  (else))
                normalized))
             (else (error "Bad pebble-site" s))))))

  (define pebble-quiet
    (make-parameter #f))

  (define prefer-pandoc
    (make-parameter #f))

  (define extra-scripts
    (make-parameter '()))

  (define extra-styles
    (make-parameter '()))

  (define pandoc-extensions
    '("md" "org" "adoc" "asciidoc" "rst"))
  ;; NOTE: Order matters here, since we're using it to search meta files
  (define basic-extensions
    '("html" "md" "sxml" "svnwiki"))
  (define all-extensions
    '("sxml" "html" "md" "org" "adoc" "asciidoc" "rst" "svnwiki"))

  (define (meta-file? path)
    (let ((normalized (normalize-pathname path))
          (source (pebble-source))
          (meta-dir (make-pathname (pebble-source) "pebble")))
      (or (equal? path meta-dir)
          (equal? (pathname-directory path) meta-dir))))

  (define (pre-file)
    (find file-exists?
          (map (lambda (ext)
                 (make-pathname (pebble-source) "pebble/pre" ext))
               basic-extensions)))
  (define (post-file)
    (find file-exists?
          (map (lambda (ext)
                 (make-pathname (pebble-source) "pebble/post" ext))
               basic-extensions)))
  (define (head-file)
    (file-exists? (make-pathname (pebble-source) "pebble/head" "html")))

  (define (preprocess-file)
    (file-exists? (make-pathname (pebble-source) "pebble/preprocess")))
  (define (process-sxml-file)
    (file-exists? (make-pathname (pebble-source) "pebble/preprocess-sxml")))
  (define (initialize-file)
    (file-exists? (make-pathname (pebble-source) "pebble/initialize")))
  (define (finalize-file)
    (file-exists? (make-pathname (pebble-source) "pebble/finalize")))




  (define (pebble-log . rest)
    (unless (pebble-quiet)
      (apply print (cons (sprintf "[~A] " (time->string (seconds->local-time)))
                         rest))
      (flush-output-port)))

  (define pebble-log-action
    (case-lambda
      ((action source-file site-file site-to-site)
       (pebble-log action " $SITE/" (enough-namestring site-file (pebble-site))
                   " to $SITE/" (enough-namestring site-file (pebble-site))))
      ((action source-file site-file)
       (pebble-log action " $SOURCE/" (enough-namestring source-file (pebble-source))
                   " to $SITE/" (enough-namestring site-file (pebble-site))))
      ((action site-file)
       (pebble-log action " $SITE/" (enough-namestring site-file (pebble-site))))))

  (define copy-function
    (make-parameter
     (cond-expand
       ;; Android/Termux doesn't do hard links
       (android "symlink")
       (else "link"))
     (lambda (m)
       (cond ((string=? m "copy")
              (lambda (old new)
                (pebble-log-action "Copying" old new)
                (copy-file old new 'clobber)))
             ((string=? m "link")
              (lambda (old new)
                (pebble-log-action "Linking" old new)
                (when (file-exists? new)
                  (delete-file new))
                (file-link old new)))
             ((string=? m "symlink")
              (lambda (old new)
                (pebble-log-action "Symlinking" old new)
                (when (file-exists? new)
                  (delete-file new))
                (create-symbolic-link old new)))
             (else (error "Unknown copy method" m))))))

  (define (find-tag tag sxml #!optional contents)
    (if (pair? sxml)
        (let ((head (car sxml)))
          (if (eqv? head tag)
              (if contents
                  (if (and (pair? (cadr sxml))
                           (eqv? '@ (caadr sxml)))
                      (cddr sxml)
                      (cdr sxml))
                  sxml)
              (or (find-tag tag (car sxml) contents)
                  (find-tag tag (cdr sxml) contents))))
        #f))

  (define (unwrap-first-instance tag sxml)
    (if (pair? sxml)
        (let ((head (car sxml)))
          (if (eqv? head tag)
              (if (and (pair? (cadr sxml))
                       (eqv? '@ (caadr sxml)))
                  (cddr sxml)
                  (cdr sxml))
              (cons (unwrap-first-instance tag (car sxml))
                    (unwrap-first-instance tag (cdr sxml)))))
        sxml))

  ;; it's pretty rough to have to do this, but pandoc doesn't treat #+title as
  ;; an h1 except in standalone mode, and then we have to get rid of a bunch of
  ;; stuff
  (define (mangle-org-html org-html)
    (let ((sxml (html->sxml org-html)))
      (call-with-output-string
       (lambda (str)
         (sxml-display-as-html
          (unwrap-first-instance
           'header
           (find-tag 'body sxml 'contents))
          str)))))

  (define (pandoc/file->html port ext)
    (let* ((org? (equal? "org" ext))
           (from (cond ((equal? ext "md") "markdown+raw_html")
                       (org? "org")
                       ((or (equal? ext "adoc") (equal? ext "asciidoc"))
                        "asciidoc")
                       ((equal? ext "rst") "rst")))
           (process (process
                     "pandoc"
                     `("-f" ,from "-t" "html"
                       .
                       ,(if org?
                            '("--shift-heading-level-by=1" "--standalone"
                              "--metadata" "title=null")
                            '()))))
           (input (process-input-port process))
           (output (process-output-port process)))
      (copy-port port input
                 (cut read-bytevector 4096 <>)
                 write-bytevector)
      (close-port input)
      (let ((html (read-string #f output)))
        (close-port output)
        (if org?
            (mangle-org-html html)
            html))))

  (define (pandoc/file->sxml input ext)
    (cdr (html->sxml (pandoc/file->html input ext))))

  (define (markdown->sxml input)
    (html->sxml (cmark->html input safe: #f)))

  (define (svnwiki->html-sxml input)
    (let ((svnwiki-sxml (svnwiki->sxml input)))
      (let translate ((sxml svnwiki-sxml))
        (match sxml
          ((('section n title . section-body) . rest)
           (apply
            list
            `(,(string->symbol (string-append "h" (number->string (- n 1)))) ,title)
            (append
             (translate section-body)
             (translate rest))))
          ((('def ('sig (type signature)) . desc) . rest)
           (let ((string-type (symbol->string type)))
             (apply
              list
              `(div (@ (data-definition ,string-type)
                       (class ,(string-append "definition " string-type)))
                    (em ,(string-append "[" string-type "] "))
                    (code ,signature))
              (append (translate desc)
                      (translate rest)))))
          (('highlight lang code)
           `(pre
             (code (@ (class ,(string-append "language-" (symbol->string lang))))
                   ,code)))

          (('link link text)
           `(a (@ (href ,link)) ,text))
          (('link link)
           `(a (@ (href ,link)) ,link))
          (('int-link link text)
           `(a (@ (href ,(string-append link ".html"))) ,text))
          (('int-link link)
           `(a (@ (href ,(string-append link ".html"))) ,link))
          (('image-link link alt)
           `(img (@ (src ,link) (alt ,alt))))
          (('image-link link)
           `(img (@ (src ,link))))
          (('tt . rest)
           (cons 'code (translate rest)))
          (((or ('toc) ('tags . tags)) . rest)
           (translate rest))
          ((a . b)
           (cons (translate a)
                 (translate b)))
          (else sxml)))))

  (define (maybe-process-sxml sxml path href)
    (let ((process-sxml (process-sxml-file)))
      (if process-sxml
          (begin
            (pebble-log "Preprocessing SXML for $SOURCE/"
                        (enough-namestring path (pebble-source)))
            (let ((proc (process process-sxml (list path href))))
              (write sxml (process-input-port proc))
              (close-port (process-input-port proc))
              (let ((processed (read (process-output-port proc))))
                (close-port (process-output-port proc))
                processed)))
          sxml)))

  (define (file->sxml path #!key preprocess href)
    (let* ((ext (pathname-extension path))
           (preproc (and preprocess (preprocess-file)))
           (port (if preproc
                     (begin
                       (pebble-log "Preprocessing $SOURCE/"
                                   (enough-namestring path (pebble-source)))
                       (let ((proc (process preproc (list path href))))
                         (close-port (process-input-port proc))
                         (process-output-port proc)))
                     (open-input-file path))))
      (call-with-port port
        (cond ((and (prefer-pandoc)
                    (member ext pandoc-extensions equal?))
               (cut pandoc/file->sxml <> ext))
              ((equal? ext "sxml")
               read-list)
              ((equal? ext "html")
               html->sxml)
              ((equal? ext "md")
               markdown->sxml)
              ((equal? ext "svnwiki")
               svnwiki->html-sxml)
              (else
               (error "Something's gone terribly wrong, contact pebble developer."))))))

  (define (file->bare-html-file in-path out-path)
    (pebble-log-action "Publishing bare" in-path out-path)
    (call-with-output-file out-path
      (lambda (out)
        (sxml-display-as-html
         (file->sxml in-path)
         out))))

  (define (bare-file? path)
    (equal? #\_ (string-ref (pathname-file path) 0)))

  (define (static-file? path)
    (subpath? path (make-pathname (pebble-source) "static")))

  (define (htmlable-file? path)
    (and (not (static-file? path))
         (member (pathname-extension path)
                 (if (prefer-pandoc)
                     all-extensions
                     basic-extensions)
                 equal?)))

  (define (file->html-file in-path out-path)
    (call-with-output-file out-path
      (lambda (output)
        (let* ((href (string-append "/" (enough-namestring out-path (pebble-site))))
               (body-sxml (file->sxml in-path #:href href #:preprocess #t))
               (body-sxml (maybe-process-sxml body-sxml in-path href))
               (first-h1 (find-tag 'h1 body-sxml 'contents))
               (pre-path (pre-file))
               (post-path (post-file))
               (head-path (head-file)))
          (pebble-log-action "Publishing" in-path out-path)
          (sxml-display-as-html
           `((*DECL* DOCTYPE html)
             (html (@ (xmlns "http://www.w3.org/1999/xhtml")
                      (lang "en"))
                   (head
                    (meta (@ (charset "utf-8")))
                    (meta (@ (name "viewport")
                             (content "width=device-width, initial-scale=1.0, user-scalable=yes")))
                    ,@(if first-h1
                          `((title ,first-h1))
                          '())
                    ,@(map
                       (lambda (style)
                         `(link (@ (rel "stylesheet") (type "text/css") (href ,style))))
                       (extra-styles))
                    ,@(map (lambda (script)
                             `(script (@ (src ,script))))
                           (extra-scripts))
                    ,@(if head-path
                          `(,(file->sxml head-path))
                          '())
                    (link (@ (rel "stylesheet") (type "text/css")
                             (href "/static/pebble.css")))
                    (script (@ (src "/static/pebble.js"))))
                   (body
                    ,@(if pre-path
                          `(,(file->sxml pre-path))
                          '())
                    (article ,body-sxml)
                    ,@(if post-path
                          `(,(file->sxml post-path))
                          '()))))
           output)))))

  (define (subpath? subpath path)
    (not (equal? (enough-namestring subpath path) subpath)))

  (define (enough-namestring pathname #!optional (defaults (current-directory)))
    (receive (origin1 base1 default-elements) (decompose-directory defaults)
      (receive (origin2 base2 elements) (decompose-directory (pathname-directory pathname))
        (cond ((not (equal? base1 base2))
               pathname)
              (else
               (let loop ((elems1 default-elements)
                          (elems2 elements))
                 (cond ((null? elems1)
                        (make-pathname (foldr make-pathname "" elems2)
                                       (pathname-strip-directory pathname)))
                       ((or (null? elems2)
                            (not (string=? (car elems1) (car elems2))))
                        pathname)
                       (else
                        (loop (cdr elems1) (cdr elems2))))))))))

  (define (source-path->site-path source-path)
    (let* ((filename (pathname-file source-path))
           (extension (pathname-extension source-path))
           (htmlable? (htmlable-file? source-path))
           (source-path (if (and (bare-file? source-path) htmlable?)
                            (pathname-replace-file source-path (substring filename 1))
                            source-path))
           (base-site-path (make-pathname
                            (pebble-site)
                            (enough-namestring source-path (pebble-source)))))
      (cond (htmlable?
             (pathname-replace-extension base-site-path "html"))
            (else base-site-path))))

  (define (source-file->site-file source-path #!optional force)
    (let* ((site-path (source-path->site-path source-path))
           (exists (file-exists? source-path))
           (source-modified (and exists (file-modification-time source-path)))
           (site-exists (file-exists? site-path))
           (site-modified (and site-exists (file-modification-time site-path)))
           (htmlable? (htmlable-file? source-path))
           (bare? (bare-file? source-path))
           (pre-path (pre-file))
           (post-path (post-file))
           (head-path (head-file))
           (preprocess-path (preprocess-file))
           (process-sxml-path (process-sxml-file)))
      (when (and exists
                 (or force
                     (not site-exists)
                     (> source-modified site-modified)
                     (and htmlable?
                          (not bare?)
                          (or (and pre-path
                                   (> (file-modification-time pre-path) site-modified))
                              (and post-path
                                   (> (file-modification-time post-path) site-modified))
                              (and head-path
                                   (> (file-modification-time head-path) site-modified))
                              (and preprocess-path
                                   (> (file-modification-time preprocess-path) site-modified))
                              (and process-sxml-path
                                   (> (file-modification-time process-sxml-path) site-modified))))))
        ;; This create-diretory was in the watch! function, but it makes more
        ;; sense to create dirs as needed. Plus I think this fixes the
        ;; non-watch case where a dir doesn't yet exist?
        (create-directory (if (directory? source-path)
                              site-path
                              (pathname-directory site-path))
                          'parents)
        (cond (htmlable?
               (if bare?
                   (file->bare-html-file source-path site-path)
                   (file->html-file source-path site-path)))
              ;; If a meta-file change triggered this, don't bother re-copying
              ;; images and non-htmlable files
              ((and (not (eqv? force #:meta-file))
                    (not (directory? source-path)))
               ((copy-function) source-path site-path))))))

  (cond-expand
    ((library inotify)
     (define (watch!)
       (init!)
       (add-watch-recursively! (pebble-source) '(create delete modify move))
       (pebble-log "Watching $SOURCE for changes")
       (let loop ((events (next-events!)))
         ;; (print events)
         (let ((event (car events)))
           (let* ((flags (event-flags event))
                  (name (event-name event))
                  (wd (event-wd event))
                  (cookie (event-cookie event))
                  (event-path (make-pathname (wd->path wd) name))
                  (site-path (source-path->site-path event-path)))
             (define (delete-it file)
               (when (file-exists? file)
                 (pebble-log-action "Deleting" file)
                 (if (member 'isdir flags)
                     (delete-directory file)
                     (delete-file file))))
             (define (create-it source-path)
               (cond ((member 'isdir flags)
                      ;; make sure to watch new dirs for changes!
                      (pebble-log-action "Watching directory" source-path)
                      (generate-site! #:dir source-path)
                      (add-watch-recursively! source-path '(create delete modify move)))
                     (else
                      (source-file->site-file source-path))))
             ;; (pebble-log flags " " event-path " " site-path)
             (cond ((meta-file? event-path)
                    (generate-site! #:force #:meta-file)
                    (loop (if (null? (cdr events)) (next-events!) (cdr events))))
                   ((member 'create flags)
                    (create-it event-path)
                    (loop (if (null? (cdr events)) (next-events!) (cdr events))))
                   ((member 'modify flags)
                    ;; dir modification shouldn't do anything, otherwise handle
                    ;; file modification
                    (unless (member 'isdir flags)
                      (source-file->site-file event-path))
                    (loop (if (null? (cdr events)) (next-events!) (cdr events))))
                   ;; uhhhhh this is kinda complicated to do in the general
                   ;; case? this assumes we will get both a moved-from and a
                   ;; moved-to in the same next-events!, which is not always
                   ;; the case, but should be fine for simple renames (e.g.
                   ;; not bulk or concurrent)
                   ((member 'moved-from flags)
                    (let ((moved-to (find
                                     (lambda (e)
                                       (and (= cookie (event-cookie e))
                                            (member 'moved-to (event-flags e))))
                                     events)))
                      (cond (moved-to
                             (let* ((wd (event-wd moved-to))
                                    (event-path (make-pathname (wd->path wd) (event-name moved-to)))
                                    (moved-to-site-path (source-path->site-path event-path)))
                               ;; TODO: fix renaming bare files... should write instead
                               (pebble-log-action "Renaming" site-path moved-to-site-path
                                                  'site-to-site)
                               (rename-file site-path moved-to-site-path 'clobber))
                             (loop
                              (if (null? (cddr events)) ;; only moved-from and moved-to
                                  (next-events!)
                                  (delete moved-to (cdr events)))))
                            ;; otherwise, treat this like a delete
                            (else
                             (delete-it site-path)
                             (loop (if (null? (cdr events)) (next-events!) (cdr events)))))))
                   ;; under the assumption above, this is just a create
                   ((member 'moved-to flags)
                    (create-it event-path)
                    (loop (if (null? (cdr events)) (next-events!) (cdr events))))
                   ((member 'delete flags)
                    (delete-it site-path)
                    (loop (if (null? (cdr events)) (next-events!) (cdr events))))
                   (else ;; catch other flags(?) like ignore
                    (loop (if (null? (cdr events)) (next-events!) (cdr events))))))))))
    (else (define watch! void)))

  (cond-expand
    ((library spiffy)
     (define (pebble-server)
       (let ((listener (tcp-listen (spiffy:server-port) 100)))
         (pebble-log "Starting server on http://localhost:" (tcp-listener-port listener))
         (spiffy:switch-user/group (spiffy:spiffy-user) (spiffy:spiffy-group))
         (spiffy:accept-loop listener tcp-accept))))
    (else (define pebble-server void)))

  (define pebble-args
    `((help "print usage" (single-char #\h))
      (source "specify source directory (default ./source)"
              (value (required "SOURCE")
                     (transformer ,pebble-source)))
      (site "specify site directory (default ./site)"
        (value (required "SITE")
               (transformer ,pebble-site)))
      (copy "how to copy files to SITE (link, copy, symlink)"
            (value (required "METHOD")
                   (transformer ,copy-function)))
      (script "extra script URI to include in head (repeatable)"
              (value (required "URI")))
      (style "extra style URI to include in head (repeatable)"
              (value (required "URI")))
      (pandoc "use pandoc to convert source files to html fragment,
                            supporting md, org, asciidoc, and rst files.")
      (force "force re-write unmodified files"
             (single-char #\f))
      (quiet "suppress output" (single-char #\q))
      (no-initialize "Don't run the initialize script")
      (no-finalize "Don't run the finalize script")
      ,@(cond-expand
          ((library inotify)
           '((watch "watch SOURCE for changes and update SITE"
                    (single-char #\w))))
          (else '()))
      ,@(cond-expand
          ((library spiffy)
           `((server "start a spiffy server with SITE as root-path"
                     (single-char #\s))
             (port "port for spiffy server"
                   (single-char #\p)
                   (value (required "PORT")
                          (transformer
                           ,(lambda (p)
                              (spiffy:server-port (string->number p))))))
             (access-log "access log for spiffy server (default quiet, stdout
                            if no FILE)"
                         (value (optional "FILE")
                                (transformer ,spiffy:access-log)))
             (error-log "error log for spiffy server (default stderr)"
                        (value (required "FILE")
                               (transformer ,spiffy:error-log)))))
          (else '()))))

  (define (pebble-usage status)
   (print "Usage: pebble [OPTION]...
version 1.2.0

An opinionated static file generator for authoring simple websites. This
software is licensed AGPL-3.0-only.

Pebble converts a source directory SOURCE into a website site directory
SITE. Source Markdown, SXML, and HTML files are wrapped with <article> and
converted to site site HTML files with reasonable meta information. Pandoc can
optionally be used to support richer Markdown as well as Org, AsciiDoc, and
reStructuredText. All other files are copied or linked as-is.

Pebble sites can be customized using these optional static files:

  SOURCE/static/pebble.css
    stylesheet included in <head>
  SOURCE/static/pebble.js
    javascript included in <head>

as well as these optional meta files omitted from SITE:

  SOURCE/pebble/head.html
    html fragment to include within <head>, before pebble static files
  SOURCE/pebble/pre.{html, md, sxml}
    fragment to include before content (e.g. header)
  SOURCE/pebble/post.{html, md, sxml}
    fragment to include after content (e.g. footer)
  SOURCE/pebble/preprocess
    an executable to preprocess files to be converted to HTML, which should
    print processed text in the same format to standard output
  SOURCE/pebble/preprocess-sxml
    an executable to preprocess source SXML from STDIN before it's wrapped in
    html metadata, which should print processed SXML to standard output
  SOURCE/pebble/initialize
    an executable script run before site generation
  SORUCE/pebble/finalize
    an executable script run after site generation

Bare HTML files without meta info or pre/post content can be generated by
prefixing supported source filenames in SOURCE with an underscore, which is
stripped in SITE.

A static pebble executable can be generated as follows:

  chicken-install pebble -D pebble-static

OPTIONS:")
    (print (usage pebble-args))
    (print "Note that some options are only available if the spiffy or inotify eggs were
installed at pebble build time, and are not shown otherwise.

Source code and bug reports at https://sr.ht/~dieggsy/pebble/")
    (exit status))

  (define (generate-site! #!key force (dir (pebble-source)))
    (find-files
     dir
     #:test (lambda (file) (not (meta-file? file)))
     #:action (lambda (file _) (source-file->site-file file force))))

  (define (main args)
    (set-environment-variable! "PEBBLE" (car args))
    (let* ((options (getopt-long (cdr args) pebble-args
                                 #:unknown-option-handler (lambda (c) (pebble-usage 1))))
           (watch (alist-ref 'watch options))
           (force (alist-ref 'force options))
           (initialize (and (not (alist-ref 'no-initialize options))
                            (initialize-file)))
           (finalize (and (not (alist-ref 'no-finalize options))
                          (finalize-file))))
      (when (eqv? #t (alist-ref 'access-log options))
        (spiffy:access-log (current-output-port)))
      (when (eqv? #t (alist-ref 'pandoc options))
        (prefer-pandoc #t))
      (extra-styles
       (filter-map (lambda (opt)
                     (if (eqv? (car opt) 'style)
                         (cdr opt)
                         #f))
                   options))
      (extra-scripts
       (filter-map (lambda (opt)
                     (if (eqv? (car opt) 'script)
                         (cdr opt)
                         #f))
                   options))
      (pebble-quiet (alist-ref 'quiet options))
      (when (alist-ref 'help options)
        (pebble-usage 0))
      (create-directory (pebble-source) 'parents)
      (create-directory (pebble-site) 'parents)
      (pebble-log "SOURCE=" (pebble-source))
      (pebble-log "SITE=" (pebble-site))
      (when initialize
        (pebble-log "Running initialize script")
        (receive (_  _ status)
            (process-wait (process-run initialize '()))
          (unless (zero? status)
            (error "Error running initialize script"))))
      (generate-site! #:force force)
      (let ((server-thread (make-thread pebble-server))
            (watch-thread (make-thread watch!)))
        (when watch
          (thread-start! watch-thread))
        (when (alist-ref 'server options)
          (thread-start! server-thread)
          (thread-join! server-thread))
        (when watch
          (thread-join! watch-thread)))
      (when finalize
        (pebble-log "Running finalize script")
        (receive (_  _ status)
            (process-wait (process-run finalize '()))
          (unless (zero? status)
            (error "Error running finalize script"))))))

  (main (command-line)))
