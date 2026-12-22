(define json-rpc-version "2.0")

(define maximum-header-size 8192)

(define json-rpc-reader (make-parameter json-read))
(define json-rpc-writer (make-parameter json-write))

(define core-error-codes
  '((parse-error . -32700)
    (invalid-request . -32600)
    (method-not-found . -32601)
    (invalid-parameters . -32602)
    (internal-error . -32603)))

(define custom-error-codes
  (make-parameter '()))

(define last-continuation
  (make-parameter #f))

(define (error-codes)
  (append core-error-codes (custom-error-codes)))

(define error-code-to-symbol-map
  (map (lambda (p)
         (cons (cdr p) (car p)))
       (error-codes)))

(define (symbol->error-code symb)
  (let ((code (assoc symb (error-codes))))
    (if (not code)
        (write-log 'error (format "symbol->error-code: invalid symbol ~s"
                                  symb))
        (cdr code))))

(define (notification? body)
  (and (list? body)
       (let ((msg-id (assoc 'id body)))
         (or (not msg-id)
             (eq? (car msg-id) 'null)))))

;;; Start the main JSON-RPC loop.
;;; `in` and `out` are scheme in/out-ports. Requests are handled according
;;; to `json-rpc-handler-table`.
(define (json-rpc-loop in out)
  (let loop ((state 'read)
             (message #f))
    (write-log 'debug
               (format "loop (state ~s) (message ~s)~%"
                       state message))
    (case state
      ((read)
       (let ((res (json-rpc-read in)))
         (write-log 'debug (format "received json: ~s" res))
         (cond ((eof-object? res) #f)
               ((not res) #f)
               ((json-rpc-parse-error? res)
                (loop 'write res))
               (else
                (loop 'eval res)))))
      ((write)
       (json-rpc-write message out)
       (flush-output-port out)
       (loop 'read #f))
      ((eval)
       (let ((res (json-rpc-compute-response message)))
         (write-log 'debug
                    (format "computed response: ~s~%"
                            res))
         (cond ((or (not res) (eof-object? res))
                ;; notification, go back to read state.
                (loop 'read #f))
               ((json-rpc-error? res)
                (loop 'write res))
               ((and (pair? res)
                     (json-rpc-exit? (cdr (assoc 'result res))))
                (loop 'stop json-rpc-exit))
               (else (loop 'write res)))))
      ((stop)
       #f)
      (else (error "invalid state" state)))))

;;; A hash-table mapping method names (strings) to handlers, which are
;;; procedures that accept a single value (array with positional arguments or
;;; object with named arguments) as argument. See tests/server.scm for an
;;; example.
(define json-rpc-handler-table
  (make-parameter '() (lambda (alist)
                        (if (null? alist)
                            ;; due to a bug in Gambit 4.9.4, alist->hash-table
                            ;; over the empty list crashes. Fixed on master.
                            (make-hash-table)
                            (alist->hash-table alist equal?)))))


(define (vector-remove-false vec)
  (list->vector (filter (lambda (x) x) (vector->list vec))))

;;; Apply procedure of request and return a complete response object.
;;; This procedure catches JSON-RPC exceptions and returns response
;;; objects instead.
;;; If the given request is a notification, return #f.
;;; `request` can be either an alist representing a single request,
;;; or a vector of alists representing batch requests.
(define (json-rpc-compute-response request)
  (define (process single-req)
    (if (list? single-req)
        (let ((response
               (guard
                   (condition
                    ((and (not (json-rpc-debug-on-error))
                          (json-rpc-error? condition))
                     (write-log 'debug (format "json-rpc-compute-response ~s" condition))
                     condition)
                    ((and (not (json-rpc-debug-on-error))
                          (json-rpc-exit? condition))
                     #f)
                    ((not (json-rpc-debug-on-error))
                     (make-json-rpc-internal-error
                      (format "Error executing request ~a" single-req))))
                 (make-response (json-rpc-dispatch single-req))))
              (req-id (assoc 'id single-req)))
          (if req-id
              (cons `(id . ,(cdr req-id)) response)
              (cons `(id . null) response)))
        (make-json-rpc-invalid-request-error
         (format "Invalid request: ~s~%" single-req))))
  (cond ((or (not request) (null? request))
         #f)
        ((json-rpc-exit? request)
         'json-rpc-exit)
        ((vector? request)              ; batch request
         (let ((num-requests (vector-length request)))
           (if (= num-requests 0)
               (cons '(id . null)
                     (make-json-rpc-invalid-request-error
                      (format "Invalid request: ~s~%" request)))
               (let ((batch-result
                      (let loop ((i 0)
                                 (acc '()))
                        (if (>= i num-requests)
                            (list->vector (reverse acc))
                            (let* ((single-req (vector-ref request i))
                                   (single-result (process single-req)))
                              (loop (+ i 1)
                                    (if (and (notification? single-req)
                                             (not (json-rpc-invalid-request-error?
                                                   single-result)))
                                        acc
                                        (cons single-result acc))))))))
                 (if (= (vector-length batch-result) 0)
                     #f
                     batch-result)))))
        (else
         (let ((response (process request)))
           (if (notification? request)
               #f
               response)))))

;;; Call a handler for `request` (alist), if available, and return its result.
;;; This procedure may raise JSON-RPC exceptions.
(define (json-rpc-dispatch request)
  (define (dispatch j)
    (let* ((method-pair (assoc 'method j))
           (params-pair (assoc 'params j)))
      (cond (method-pair
             (let ((method-name (cdr method-pair)))
               (cond ((and (not (pair? method-name))
                           (string? method-name))
                      (let* ((method (hash-table-ref/default
                                      (json-rpc-handler-table)
                                      method-name
                                      #f)))
                        (cond ((not method)
                               (raise
                                (make-json-rpc-method-not-found-error
                                 (format "Method not found: ~s" method-name))))
                              (params-pair
                               (let ((params (extract-params params-pair)))
                                 (method params)))
                              (else (method)))))
                     (else
                      (write-log 'debug
                                 (format "json-rpc-dispatch: invalid method name ~s~%"
                                         method-name))
                      (raise
                       (make-json-rpc-invalid-request-error
                        (format "Invalid method name ~s~%"
                                method-name)))))))
            (else
             (write-log 'debug (format "json-rpc-dispatch: missing method: ~s~%"
                                       j))
             (raise (make-json-rpc-invalid-request-error
                     "Invalid Request"))))))
  (dispatch request))

(define json-rpc-exit 'json-rpc-exit)

(define (json-rpc-exit? req)
  (eq? req 'json-rpc-exit))

(define (json-rpc-read in-port)
  (guard
      (condition
       ((not (json-rpc-debug-on-error))
        (write-log 'debug
                   (format "json-rpc error: ~s~%" condition))
        (read-all in-port)
        (make-json-rpc-parse-error
         (format "Json parse error: ~s~%" condition))))
    ((json-rpc-reader) in-port)))

(define (json-rpc-write scm out-port)
  (guard
      (condition
       (else
        (write-log 'debug
                   (format "json-rpc-write error: ~s~%" condition))
        (make-json-rpc-internal-error
         (format "Json internal error: ~s~%" condition))))
    ((json-rpc-writer) scm out-port)))

(define (make-response result)
  `((jsonrpc . ,json-rpc-version)
    (result . ,result)))

(define (extract-params params-pair)
  (cdr params-pair))

(define-syntax define-json-rpc-error
  (syntax-rules ()
    ((define-json-rpc-error ctor pred error-symbol)
     (begin
       (define (ctor . args)
         (let* ((message (if (null? args) 'null (car args)))
                (res `((json-rpc . ,json-rpc-version)
                       (error . ((message . ,message)
                                 (code . ,(alist-ref error-symbol
                                                     (error-codes))))))))
           res))
       (define (pred condition)
         (and (pair? condition)
              (let ((error-pair (assoc 'error condition)))
                (and error-pair
                     (let ((code-pair (assoc 'code (cdr error-pair)))
                           (error-code (alist-ref error-symbol
                                                  (error-codes))))
                       (and code-pair
                            error-code
                            (= (cdr code-pair) error-code)))))))))))

(define-json-rpc-error
  make-json-rpc-internal-error
  json-rpc-internal-error?
  'internal-error)

(define-json-rpc-error
  make-json-rpc-parse-error
  json-rpc-parse-error?
  'parse-error)

(define-json-rpc-error
  make-json-rpc-invalid-request-error
  json-rpc-invalid-request-error?
  'invalid-request)

(define-json-rpc-error
  make-json-rpc-method-not-found-error
  json-rpc-method-not-found-error?
  'method-not-found)

(define (make-json-rpc-custom-error error-symbol msg)
  `((json-rpc . ,json-rpc-version)
    (error . `((message . ,msg)
               (code . ,(alist-ref error-symbol (custom-error-codes)))))))

(define (json-rpc-custom-error? condition)
  (and (pair? condition)
       (let ((error-pair (assoc 'error condition)))
         (and error-pair
              (let ((code-pair (assoc 'code (cdr error-pair))))
                (and code-pair
                     (member (cdr code-pair)
                             (map cdr (error-codes)))))))))

(define (json-rpc-error? condition)
  (and (pair? condition)
       (let ((error-pair (assoc 'error condition)))
         (and error-pair
              (let ((code-pair (assoc 'code (cdr error-pair))))
                (and code-pair
                     (member (cdr code-pair)
                             (map cdr (error-codes)))))))))

(define (json-rpc-error-contents err)
  (cdr err))

(define (truncate-string str)
  (define max-length 150)
  (if (< (string-length str) max-length)
      str
      (string-append (string-take str max-length) " ...")))
