(define (alist-ref key alist #!optional (compare? equal?))
  (let loop ((rem alist))
    (if (null? rem)
        #f
        (let ((pair (car rem)))
          (if (compare? (car pair) key)
              (cdr pair)
              (loop (cdr rem)))))))

;; ignored for now
(define tcp-read-timeout (make-parameter #f))

(define (tcp-listen port-number)
  (open-tcp-server port-number))

(define (tcp-accept listener)
  (let ((p (read listener)))
    (values p p)))

(define (tcp-close listener)
  (close-port listener))

(define (tcp-connect tcp-address tcp-port-number)
  (let ((p (open-tcp-client tcp-port-number)))
    (values p p)))

(define write-string-standard write-string)
