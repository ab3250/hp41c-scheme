;;; logger.scm - Simple structured logging for CHICKEN Scheme
;;;
;;; Copyright (c) 2026, Rolando Abarca
;;; BSD 3-Clause License - see LICENSE file

(module logger
  (logger/level
   logger/output
   logger/format
   logger/module-levels
   logger/set-module-level!
   logger/disable-module!
   logger/log
   logger/d
   logger/i
   logger/w
   logger/e
   logger/install
   logger/error-hook
   logger/lock
   logger/make-flock-lock)

  (import scheme
          chicken.base
          chicken.bitwise
          chicken.string
          chicken.port
          chicken.time
          chicken.time.posix
          chicken.file.posix
          (only srfi-1 filter)
          srfi-180)

  ;; CHICKEN 6 moved make-parameter from chicken.base to (scheme base)
  (cond-expand
    (chicken-6 (import (only (scheme base) make-parameter)))
    (else))

  ;; Parameters
  (define logger/level  (make-parameter 'debug))
  (define logger/output (make-parameter ##sys#standard-output))
  (define logger/format (make-parameter 'text))
  (define logger/module-levels (make-parameter '()))  ;; alist of (module-name . level)

  ;; Optional hook: (lambda (message level) ...) called for warn/error logs.
  ;; level: 1=warning, 2=error
  (define logger/error-hook (make-parameter #f))

  ;; Optional cross-process advisory lock. #f disables locking. Otherwise a
  ;; pair (acquire-thunk . release-thunk) called around each write.
  (define logger/lock (make-parameter #f))

  ;; CHICKEN 5's fcntl-based file-lock/blocking returns a lock object that
  ;; file-unlock consumes; CHICKEN 6 switched to flock(2), where file-unlock
  ;; takes the locked port itself.
  (cond-expand
    (chicken-6
     (define (acquire-lock port) (file-lock/blocking port) port)
     (define (release-lock lock) (file-unlock lock)))
    (else
     (define (acquire-lock port) (file-lock/blocking port))
     (define (release-lock lock) (file-unlock lock))))

  ;; Build an advisory POSIX file-lock pair from a lockfile path via
  ;; chicken.file.posix (fcntl on CHICKEN 5, flock on CHICKEN 6; both are
  ;; released by the OS if the process dies). The lockfile port is opened
  ;; lazily on first acquire and reused for the life of the process.
  (define (logger/make-flock-lock path)
    (let ((port #f)
          (active #f))
      (cons (lambda ()
              (unless port
                (set! port (open-output-file*
                            (file-open path
                                       (bitwise-ior open/wronly open/creat open/append)
                                       #o644))))
              (set! active (acquire-lock port)))
            (lambda ()
              (when active
                (release-lock active)
                (set! active #f))))))

  ;; Set log level for a specific module
  (define (logger/set-module-level! module-name level)
    (let ((current (logger/module-levels)))
      (logger/module-levels
       (cons (cons module-name level)
             (alist-delete module-name current eq?)))))

  ;; Disable logging for a specific module
  (define (logger/disable-module! module-name)
    (logger/set-module-level! module-name 'none))

  ;; Helper to delete from alist
  (define (alist-delete key alist eq-fn)
    (filter (lambda (pair) (not (eq-fn (car pair) key))) alist))

  ;; Level priority (higher = more important, 'none = disabled)
  (define (level->priority level)
    (case level
      ((debug) 0)
      ((info)  1)
      ((warn)  2)
      ((error) 3)
      ((none)  999)  ;; effectively disables logging
      (else    0)))

  (define (level->string level)
    (case level
      ((debug) "DEBUG")
      ((info)  "INFO")
      ((warn)  "WARN")
      ((error) "ERROR")
      (else    "UNKNOWN")))

  ;; ISO timestamp
  (define (current-iso-timestamp)
    (let ((now (seconds->utc-time)))
      (time->string now "%Y-%m-%dT%H:%M:%SZ")))

  ;; Get effective log level for a module (module-specific or global fallback)
  (define (effective-level-for module-name)
    (let ((module-entry (assq module-name (logger/module-levels))))
      (if module-entry
          (cdr module-entry)
          (logger/level))))

  ;; Map log level symbol to error-hook level integer
  (define (level->hook-level level)
    (case level
      ((warn)  1)
      ((error) 2)
      (else    #f)))

  ;; Treat one extra alist argument as structured fields.  This only checks the
  ;; outer shape so the common string-concatenation path stays cheap.
  (define (structured-fields rest)
    (and (pair? rest)
         (null? (cdr rest))
         (let ((fields (car rest)))
           (and (or (null? fields)
                    (and (pair? fields)
                         (pair? (car fields))))
                fields))))

  ;; Core logging function
  (define (logger/log module-name level msg . rest)
    (when (>= (level->priority level) (level->priority (effective-level-for module-name)))
      (let* ((fields (structured-fields rest))
             (full-msg (if fields (conc msg) (apply conc msg rest)))
             (text-msg (if fields
                           (apply conc msg " " (map ->string rest))
                           (apply conc msg rest)))
             (ts (current-seconds))
             (now (seconds->utc-time ts))
             (str-now (time->string now "%Y-%m-%dT%H:%M:%SZ"))
             (mod-str (symbol->string module-name))
             (line (case (logger/format)
                     ((json)
                      (string-append
                       (with-output-to-string
                         (lambda ()
                           (json-write (append `((ts . ,ts)
                                                 (level . ,(symbol->string level))
                                                 (module . ,mod-str)
                                                 (message . ,full-msg))
                                               (or fields '())))))
                       "\n"))
                     (else
                      (string-append str-now " [" (level->string level) "] ["
                                     mod-str "] " text-msg "\n"))))
             (port (logger/output))
             (lock (logger/lock)))
        (if lock
            (dynamic-wind
              (lambda () ((car lock)))
              (lambda ()
                (display line port)
                (flush-output port))
              (lambda () ((cdr lock))))
            (begin
              (display line port)
              (flush-output port)))
        ;; Error hook for warn/error
        (let ((hook (logger/error-hook))
              (hook-level (level->hook-level level)))
          (when (and hook hook-level)
            (hook (conc "[" mod-str "] " full-msg) hook-level))))))

  ;; Convenience functions (global module)
  (define (logger/d msg . rest) (apply logger/log 'GLOBAL 'debug msg rest))
  (define (logger/i msg . rest) (apply logger/log 'GLOBAL 'info msg rest))
  (define (logger/w msg . rest) (apply logger/log 'GLOBAL 'warn msg rest))
  (define (logger/e msg . rest) (apply logger/log 'GLOBAL 'error msg rest))

  ;; Install macro - generates module-local logging functions
  (define-syntax logger/install
    (er-macro-transformer
     (lambda (x r c)
       (let ((module-name (cadr x)))
         `(,(r 'begin)
           (,(r 'define) (d msg . rest) (apply logger/log ',module-name 'debug msg rest))
           (,(r 'define) (i msg . rest) (apply logger/log ',module-name 'info msg rest))
           (,(r 'define) (w msg . rest) (apply logger/log ',module-name 'warn msg rest))
           (,(r 'define) (e msg . rest) (apply logger/log ',module-name 'error msg rest)))))))
)
