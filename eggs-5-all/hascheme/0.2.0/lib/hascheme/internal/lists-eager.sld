(define-library (hascheme internal lists-eager)
  ;; Lazy procedures that are implemented using eagerness and mutation.
  ;; This is an example of how to use eager Scheme to efficiently implement
  ;; things in lazy Scheme.
  (import (scheme base) (hascheme implementation-support))
  (export partition-eager span-eager split-at-eager)
  (begin
    (define (delayed-tconc-push! tconc x promise)
      (let ((new-pair (cons x promise)))
        (if (null? (cdr tconc))
            (begin
              (set-car! tconc new-pair)
              (set-cdr! tconc new-pair))
            (begin
              (set-cdr! (cdr tconc) new-pair)
              (set-cdr! tconc new-pair)))
        new-pair))
    (define (span-eager pred list)
      (delay-force
       (letrec* ((span (cons '() '()))
                 (scanning? #t)
                 (update-spanned!
                  (lambda ()
                    (delay-force
                     (cond
                       ((not scanning?) '())
                       ((null? (force list)) '())
                       ((force (pred (car list)))
                        (delayed-tconc-push! span
                                             (car (force list))
                                             (update-spanned!)))
                       (else (set! scanning? #f)
                             '())))))
                 (flush-all!
                  (lambda ()
                    (if scanning?
                        (begin
                          (force (update-spanned!))
                          (flush-all!))
                        (cdr (force list))))))
         (list (update-spanned!)
               (flush-all!)))))
    (define (split-at-eager list n)
      (delay-force
       (letrec* ((taken (cons '() '()))
                 (update-taken!
                  (lambda ()
                    (delay-force
                     (cond
                       ((zero? n) '())
                       ((null? (force list))
                        (error "list too short"))
                       (else
                        (set! n (- n 1))
                        (delayed-tconc-push! taken
                                             (car (force list))
                                             (update-taken!)))))))
                 (take-all!
                  (lambda ()
                    (if (zero? n)
                        list
                        (begin
                          (force (update-taken!))
                          (take-all!))))))
         (set! n (force n))
         (list (update-taken!) (take-all!)))))
    (define (partition-eager pred list)
      ;; Parition a list into two in a single pass.
      ;; 
      ;; This procedure returns a list of two promises.
      ;; Forcing one promise will scan the list until it hits the next
      ;; valid value (or the end of the list), updating the lists as it
      ;; goes along.
      (delay-force
       (letrec* ((true (cons '() '()))
                 (false (cons '() '()))
                 (update-scan!
                  (lambda (condition)
                    (delay-force
                     (if (null? (force list))
                         '()
                         (let* ((ret (force (pred (car list))))
                                (tconc (if ret true false)))
                           (delayed-tconc-push! tconc
                                                (car (force list))
                                                (update-scan! condition))
                           (if (boolean=? condition (not (not ret)))
                               (cdr tconc)
                               (update-scan! condition))))))))
         (list (update-scan! #t) (update-scan! #f)))))))