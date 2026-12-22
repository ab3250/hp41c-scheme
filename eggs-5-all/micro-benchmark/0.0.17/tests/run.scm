;;;; run.scm  -*- Scheme -*-

;chicken-install invokes as "<csi> -s run.scm <eggnam>"

(import scheme
  (only (chicken pathname)
    make-pathname pathname-file pathname-replace-directory
    pathname-strip-extension pathname-directory)
  (only (chicken process) system)
  (only (chicken process-context)
    command-line-arguments get-environment-variable executable-pathname)
  (only (chicken format) format)
  (only (chicken sort) sort)
  (only (chicken file) file-exists? find-files)
  (only (chicken irregex) irregex irregex-match?))

;; Globals

; Where to find CHICKEN binaries

(define *bin* (pathname-directory (executable-pathname)))

(define *csi* (or (get-environment-variable "CHICKEN_CSI") (make-pathname *bin* "csi")))
(define *csc* (or (get-environment-variable "CHICKEN_CSC") (make-pathname *bin* "csc")))

; What options for the test run

(define *csi-init-options* '())

(define *csc-init-options* '(
  ;"-disable-interrupts"
  "-inline-global" "-inline" "-local"
  "-specialize" "-strict-types"
  "-optimize-leaf-routines" "-clustering" "-lfa2"
  "-no-trace" "-no-lambda-info" "-unsafe"))

(define *test-directory* ".")
(define *test-extension* "scm")
(define *test-files-rx* (irregex `(: (+ graph) #\- "test" #\. ,*test-extension*)))

(include-relative "run-ident")

;; Support

(define (system-must cmd)
  (let ((stat (system cmd)))
    (if (zero? stat) 0
        ;failed, actual code irrelevant
        (exit 1) ) ) )

(define (remove rmv? ls)
  (let loop ((ls ls) (os '()))
    (cond ((null? ls)
            (reverse os))
          ((rmv? (car ls))
            (loop (cdr ls) os))
          (else
            (loop (cdr ls) (cons (car ls) os))) ) ) )

(define (remove/list os ls) (remove (cut member <> os) ls))

;; Test Run Support

(define (egg-name #!optional (args (command-line-arguments)) (def EGG-NAME))
  (cond ((not (null? args))
          (car args))
        (def)
        (else
          (error 'run "cannot determine egg-name")) ) )

(define (csi-options)
  (remove/list *csi-excl-options* (append *csi-options* *csi-init-options*)) )

(define (csc-options)
  (remove/list *csc-excl-options* (append *csc-options* *csc-init-options*)) )

(define (test-filename name) (string-append name "-test"))

(define (make-test-pathname name)
  (make-pathname *test-directory* (test-filename name) *test-extension*) )

(define (matching-test-file? x #!optional (remvs '()))
  (and (irregex-match? *test-files-rx* x) (not (member x remvs))) )

(define (test-files)
  (let ((remvs (map make-test-pathname *test-excl-names*)))
    (find-files *test-directory*
                #:test (cut matching-test-file? <> remvs)
                #:limit 0) ) )

(define (test-files-in-order) (sort (test-files) *test-order*))

(define (ensure-test-pathname name)
  (if (irregex-match? *test-files-rx* name) name
      (make-test-pathname name)) )

(define (options->string opts)
  ;FIXME map ->string over options & allow symbols, etc, not just strings
  (apply string-append (intersperse opts " ")) )

;; Run Tests

(define (run-test-evaluated source opts)
  (let ((optstr (options->string opts)))
    (format #t "*** ~A ~A ~A ***~%" *csi* (pathname-file source) optstr)
    (system-must (string-append *csi* " " optstr " -s " source)) ) )

(define (run-test-compiled source opts)
  (let ((optstr (options->string opts)))
    (format #t "*** ~A ~A ~A ***~%" *csc* (pathname-file source) optstr)
    ;csc output is in current directory
    (system-must (string-append *csc* " " optstr " " source)) )
  (system-must (pathname-replace-directory (pathname-strip-extension source) *test-directory*)) )

(define (run-test #!optional
                  (name (egg-name))
                  (csc-options (csc-options))
                  (csi-options (csi-options)))
  (let ((source (ensure-test-pathname name)))
    (unless (file-exists? source)
      (error 'run "no such file" source) )
    (run-test-evaluated source csi-options)
    (newline)
    (run-test-compiled source csc-options) ) )

(define (run-tests #!optional
                   (tests (test-files-in-order))
                   (csc-options (csc-options))
                   (csi-options (csi-options)))
  (for-each (cut run-test <> csc-options csi-options) tests) )

;; Do Tests

(run-tests)
