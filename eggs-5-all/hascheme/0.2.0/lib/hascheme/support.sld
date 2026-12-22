(define-library (hascheme support)
  (import (scheme base) (hascheme implementation-support))
  (export user-defined-forcers recursive-force)
  (begin
    (define user-defined-forcers
      (make-parameter
       (list (cons procedure?
                   (lambda (x)
                     (lambda args
                       (recursive-force (apply x args))))))))
    (define (find-user-defined-forcer x)
      (let loop ((forcers (user-defined-forcers)))
        (cond
          ((null? forcers) #f)
          (((caar forcers) x) (cdar forcers))
          (else (loop (cdr forcers))))))
    (define (recursive-force x)
      (let ((x (force x)))
        (cond
          ((pair? x) (cons (recursive-force (car x))
                           (recursive-force (cdr x))))
          ((vector? x) (vector-map recursive-force x))
          ((find-user-defined-forcer x) => (lambda (forcer) (forcer x)))
          (else x))))))