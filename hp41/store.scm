;;;; hp41/store.scm -- the folder where everything is kept
;;;; hp41c-scheme v1.2.0 -- made by Claude AI
;;;
;;;     ~/.config/hp41c-scheme/
;;;       functions/      your .txt and .scm files, loaded at every start
;;;       state           stack, registers, programs, keys ...
;;;       settings
;;;       my-style.css    your colors, if you make one
;;;
;;; To use another folder, say --dir FOLDER on the command line, or put
;;; it in the environment variable HP41C_DIR.  --dir wins.

(define-library (hp41 store)

  (export parse-arguments default-folder usage
          open-store store-folder store-file store-functions-folder
          store-calc store-news store-save!
          setting set-setting! folder-of)

  (import (scheme base)
          (scheme file)
          (scheme read)
          (scheme write)
          (only (chicken sort) sort)
          (only (chicken file)
                create-directory directory directory-exists? rename-file)
          (only (chicken process-context)
                current-directory get-environment-variable)
          (hp41 number)
          (hp41 words)
          (hp41 calc)
          (hp41 state)
          (hp41 loader))

  (begin

    ;;; --- The command line --------------------------------------------

    (define usage
      "Usage: [--dir FOLDER] [FILE ...]
  --dir FOLDER   keep everything in FOLDER, not ~/.config/hp41c-scheme
  --terminal     no window, use the terminal (hp41c and the AppImage)
  --help         show this
  FILE           also load this function file, .txt or .scm
The environment variable HP41C_DIR also sets the folder.  --dir wins.")

    ;; Returns a list: the folder, then the files to load.  Returns #f
    ;; if somebody asked for help.
    (define (parse-arguments arguments)
      (let loop ((arguments arguments) (folder #f) (files '()))
        (if (null? arguments)
            (cons (whole-path (or folder
                                  (environment "HP41C_DIR")
                                  (default-folder)))
                  (reverse files))
            (let ((this (car arguments))
                  (rest (cdr arguments)))
              (cond ((string=? this "--help") #f)
                    ((string=? this "--dir")
                     (when (or (null? rest) (string=? (car rest) ""))
                       (error "--dir needs a folder after it"))
                     (loop (cdr rest) (car rest) files))
                    ((starts-with? this "--dir=")
                     (loop (cons "--dir" (cons (substring this 6) rest))
                           folder files))
                    ((starts-with? this "--")
                     (error "unknown option" this))
                    (else (loop rest folder (cons this files))))))))

    (define (whole-path folder)
      (if (starts-with? folder "/")
          folder
          (string-append (current-directory) "/" folder)))

    (define (starts-with? text start)
      (and (>= (string-length text) (string-length start))
           (string=? (substring text 0 (string-length start)) start)))

    ;; Linux programs keep such things in ~/.config, or wherever
    ;; XDG_CONFIG_HOME says.
    (define (default-folder)
      (string-append (or (environment "XDG_CONFIG_HOME")
                         (string-append (or (environment "HOME") ".")
                                        "/.config"))
                     "/hp41c-scheme"))

    ;; An environment variable, or #f if it is missing or empty.
    (define (environment name)
      (let ((value (get-environment-variable name)))
        (and value (not (string=? value "")) value)))

    ;;; --- The store ---------------------------------------------------

    (define-record-type store
      (make-store folder settings base calc news saved)
      store?
      (folder   store-folder)
      (settings store-settings set-store-settings!)     ; (name . value)s
      (base     store-base set-store-base!)     ; from function files only
      (calc     store-calc set-store-calc!)     ; the one to start with
      (news     store-news set-store-news!)     ; what to tell you, or #f
      (saved    store-saved set-store-saved!))  ; the last one we saved

    (define (store-file s name)
      (string-append (store-folder s) "/" name))
    (define (store-functions-folder s)
      (store-file s "functions"))

    ;; Open a folder, making it if need be, and get the calculator ready.
    ;; Whatever goes wrong becomes news.  You always get a calculator.
    (define (open-store folder)
      (let ((s (make-store folder '() new-calc new-calc #f #f)))
        (attempt s "Can't use this folder"
                 (lambda ()
                   (create-directory (store-functions-folder s) #t)))
        (attempt s "Settings" (lambda () (load-settings s)))
        (when (setting s 'functions)
          (load-function-folder s))
        (set-store-calc! s (store-base s))
        (when (setting s 'remember)
          (attempt s "Starting fresh" (lambda () (load-state s))))
        s))

    ;; Run something.  If it raises an error, make that the news.
    (define (attempt s what action)
      (guard (e ((error-object? e)
                 (tell s (string-append what ": " (error->string e))))
                ((hp-error? e)
                 (tell s (string-append what ": " (hp-error-message e)))))
        (action)))

    ;; Keep the first news, which is usually the cause of the rest.
    (define (tell s text)
      (unless (store-news s)
        (set-store-news! s text)))

    ;;; --- Files -------------------------------------------------------

    (define (read-file file)
      (call-with-input-file file read))

    ;; Write to a new file, then put it in place of the old one.  If the
    ;; computer stops halfway, the old one is still whole.
    (define (write-file file items)
      (let ((new (string-append file ".new")))
        (when (file-exists? new) (delete-file new))
        (call-with-output-file new
          (lambda (port)
            (write-string "(" port)
            (write (car items) port)
            (for-each (lambda (item)
                        (write-string "\n " port)
                        (write item port))
                      (cdr items))
            (write-string ")\n" port)))
        (rename-file new file #t)))

    ;;; --- Settings ----------------------------------------------------

    (define default-settings
      '((remember . #t)                 ; save and restore everything
        (functions . #t)))              ; load the functions folder

    (define (setting s name)
      (let ((found (or (assq name (store-settings s))
                       (assq name default-settings))))
        (and found (cdr found))))

    (define (set-setting! s name value)
      (set-store-settings!
       s
       (cons (cons name value)
             (let loop ((settings (store-settings s)))
               (cond ((null? settings) '())
                     ((eq? (car (car settings)) name) (cdr settings))
                     (else (cons (car settings) (loop (cdr settings))))))))
      (write-file (store-file s "settings")
                  (cons 'hp41c-settings (store-settings s))))

    (define (load-settings s)
      (let ((file (store-file s "settings")))
        (when (file-exists? file)
          (let ((data (read-file file)))
            (unless (and (list? data) (pair? data)
                         (eq? (car data) 'hp41c-settings))
              (error "can't read" file))
            (set-store-settings! s (cdr data))))))

    ;;; --- The functions folder ----------------------------------------

    ;; Files may use each other's functions.  So go round and round: put
    ;; aside the ones that fail, and try them again, as long as that
    ;; helps.
    (define (load-function-folder s)
      (let loop ((files (function-files s)) (failed '()) (progress? #f))
        (cond ((and (null? files) (null? failed)) #t)
              ((and (null? files) progress?)
               (loop (reverse failed) '() #f))
              ((null? files)
               (for-each (lambda (file)
                           (attempt s (file-name file)
                                    (lambda () (load-into-base s file))))
                         (reverse failed)))
              ((guard (e ((error-object? e) #f))
                 (load-into-base s (car files))
                 #t)
               (loop (cdr files) failed #t))
              (else
               (loop (cdr files) (cons (car files) failed) progress?)))))

    (define (load-into-base s file)
      (set-store-base! s (load-functions (store-base s) file)))

    (define (function-files s)
      (let ((folder (store-functions-folder s)))
        (if (directory-exists? folder)
            (let loop ((names (sort (directory folder) string<?)))
              (cond ((null? names) '())
                    ((or (ends-with? (car names) ".txt")
                         (ends-with? (car names) ".scm"))
                     (cons (string-append folder "/" (car names))
                           (loop (cdr names))))
                    (else (loop (cdr names)))))
            '())))

    (define (ends-with? text end)
      (let ((start (- (string-length text) (string-length end))))
        (and (>= start 0)
             (string=? (substring text start (string-length text)) end))))

    ;; The part before the last slash.
    (define (folder-of path)
      (let ((size (- (string-length path) (string-length (file-name path)))))
        (if (> size 1) (substring path 0 (- size 1)) ".")))

    ;; The part after the last slash.
    (define (file-name path)
      (let loop ((i (string-length path)))
        (if (or (zero? i) (char=? (string-ref path (- i 1)) #\/))
            (substring path i (string-length path))
            (loop (- i 1)))))

    ;;; --- The state ---------------------------------------------------

    ;; If the state can't be read, move it out of the way but keep it.
    (define (load-state s)
      (let ((file (store-file s "state")))
        (when (file-exists? file)
          (guard (e (#t (rename-file file (string-append file ".bad") #t)
                        (raise e)))
            (set-store-calc! s (data->calc (read-file file)
                                           (store-base s)))))))

    ;; Save a calculator, unless it is the one we saved last.  Returns #f,
    ;; or what went wrong.
    (define (store-save! s c)
      (if (or (eq? c (store-saved s)) (not (setting s 'remember)))
          #f
          (guard (e ((error-object? e)
                     (string-append "Could not save: " (error->string e))))
            (write-file (store-file s "state") (calc->data c (store-base s)))
            (set-store-saved! s c)
            #f)))))
