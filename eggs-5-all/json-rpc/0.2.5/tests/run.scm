(cond-expand
 (chicken (import (chicken file)
                  (chicken port)
                  (chicken process)
                  medea
                  r7rs
                  scheme
                  srfi-18
                  (srfi 64)))
 (guile (import (except (scheme base)
                        cond-expand
                        error
                        for-each
                        assoc
                        include
                        raise)
                (srfi srfi-18)
                (srfi srfi-64)))
 (gambit (import (_test))))

(cond-expand
 (gambit (import (scheme-json-rpc json-rpc)
                 (scheme-json-rpc lolevel)
                 (only (srfi 13) string-trim-right))
         (include "../srfi/180/body.scm"))
 (else (import (json-rpc)
               (json-rpc lolevel))))

(cond-expand
 (chicken (define json-read read-json))
 (gambit (define (create-temporary-file)
           (let ((res (shell-command "mktemp" #t)))
             (string-trim-right (cdr res) #\newline)))
         (define (alist-ref key alist)
           (let ((p (assoc key alist)))
             (if p
                 (cdr p)
                 #f))))
 (guile (import (only (srfi 60) arithmetic-shift bitwise-ior)
                (only (rnrs base (6)) infinite?))
        (include "../srfi/180/body.scm")
        (define (alist-ref key alist)
          (let ((p (assoc key alist)))
            (if p
                (cdr p)
                #f)))
        (define (create-temporary-file)
          (let ((name (tmpnam)))
            (with-output-to-file name
              (lambda () (display "")))
            name)))
 (else))

(define server-in-file (make-parameter #f))
(define server-out-file (make-parameter #f))

(define (run-server)
  (define server-thread
    (thread-start!
     (make-thread
      (lambda ()
        (parameterize
            ((json-rpc-log-level 'error)
            (json-rpc-handler-table
              `(("hello" . ,(lambda (params)
                              (let ((name (cdr (assoc 'name params))))
                                (string-append "Hello " name))))
                ("crash" . ,(lambda (params)
                              (raise (make-json-rpc-internal-error
                                      "Crash"))))
                ("exit" . ,(lambda (params)
                             (json-rpc-exit)
                             #f)))))
          (call-with-input-file (server-in-file)
            (lambda (in-port)
              (call-with-output-file (server-out-file)
                (lambda (out-port)
                  (json-rpc-loop in-port out-port))))))))))
  (thread-join! server-thread))

(define (run-test method params expected-result)
  (parameterize ((server-out-file (create-temporary-file))
                 (server-in-file (create-temporary-file)))
    (call-with-input-file (server-out-file)
      (lambda (in-port)
        (call-with-output-file (server-in-file)
          (lambda (out-port)
            (guard (condition (#t))
                   (json-rpc-call in-port
                                  out-port
                                  method
                                  '((name . "World!")))
                   (run-server))
            (with-input-from-file (server-out-file)
              (lambda ()
                (read-line) ;;ignore Content-Length header
                (let ((response (json-read)))
                  (if expected-result
                      (begin
                        (test-equal expected-result (alist-ref 'result response))
                        (test-eq #f (alist-ref 'error response)))
                      (begin
                        (test-assert
                         (alist-ref 'error response))
                        (test-eq #f (alist-ref 'result response)))))))))))))

(test-begin "json-rpc tests")

(run-test "hello" '((name . "World!")) "Hello World!")
(run-test "hellow" '((name . "World!")) #f)
(run-test "crash" '((name . "World!")) #f)

(test-end "json-rpc tests")

