;;
;; Simple benchmarking program to compare set-difference on hash
;; tables, lsets and slsets.
;;
;; Note that the tests for slset is severely disadvantaged because
;; the hash tables are created with the size of the set, which
;; normally would not be the case because you can't predict ahead of
;; time how big it would get.  Also, the symbols have a short string
;; value which makes hashing fast.  Slsets don't care about the symbol
;; size and don't need a preallocated size.

(declare (disable-interrupts))

(import (chicken fixnum) (chicken string) (chicken process-context) (chicken time) (only srfi-1 lset-difference) srfi-69 slset)

(unless (= (length (command-line-arguments)) 2)
  (error "Need impl name (one of lset, slset, (cached-)symbolset, (cached-)hash-table or (cached-)srfi-69) and set size (number or 'loop')"))

(define impl (string->symbol (car (command-line-arguments))))
(define requested-size (string->number (cadr (command-line-arguments))))

(define-inline (list-tabulate n fun)
  (let lp ((i 0)
           (res '()))
    (if (= i n)
        res
        (lp (add1 i)
            (cons (fun i) res)))))

;; Super-hacky way to determine impact of caching the hash value in a symbol.
;; We abuse the symbol's toplevel value slot to store the hash.  A slightly
;; cleaner but slower implementation could use the plist to store it.
;; Oddly enough, the impact seems very minor.
(define symbol-cache? #f)

(define-inline (filter pred lst)
  (let lp ((lst lst)
           (res '()))
    (cond ((null? lst) (reverse res))
          ((not (pred (car lst))) (lp (cdr lst) res))
          (else (lp (cdr lst) (cons (car lst) res))))))

;;;;;;;;;;;;
;;; Quick and dirty hash table as used in CHICKEN internally
;;;;;;;;;;;;

(define hash-symbol
  (let ((cache-s #f)
	(cache-h #f)
	;; NOTE: All low-level hash tables share the same randomization factor
	(rand (##core#inline "C_rand" #x10000)))
    (lambda (s n)
      (cond ((not (##core#inline "C_unboundvaluep" (##sys#slot s 0))) ; Repeated here for cached-srfi-69
             (##core#inline "C_fixnum_modulo" (##sys#slot s 0) n))
            ((eq? s cache-s)
             (##core#inline "C_fixnum_modulo" cache-h n))
            (else
             (let ((bv (##sys#slot s 1)))
	       (set! cache-s s)
	       (set! cache-h (##core#inline "C_u_i_bytevector_hash" bv 0 (fx- (##sys#size bv) 1) rand))
               (when symbol-cache?
                 (##sys#setslot s 0 cache-h))
	       (##core#inline "C_fixnum_modulo" cache-h n)))))))

(define-inline (fast-hash-symbol s n)
  (if (not (##core#inline "C_unboundvaluep" (##sys#slot s 0)))
      (##core#inline "C_fixnum_modulo" (##sys#slot s 0) n)
      (hash-symbol s n)))

(define (make-my-hash-table #!optional (size 301))
  (make-vector size '()))

(define (my-hash-table-ref ht key)
  (let loop ((bucket (##sys#slot ht (fast-hash-symbol key (##sys#size ht)))))
    (and (not (eq? '() bucket))
	 (if (eq? key (##sys#slot (##sys#slot bucket 0) 0))
	     (##sys#slot (##sys#slot bucket 0) 1)
	     (loop (##sys#slot bucket 1))))))

(define (my-hash-table-set! ht key val)
  (let* ((k (fast-hash-symbol key (##sys#size ht)))
	 (ib (##sys#slot ht k)))
      (let loop ((bucket ib))
	(if (eq? '() bucket)
	    (##sys#setslot ht k (cons (cons key val) ib))
	    (if (eq? key (##sys#slot (##sys#slot bucket 0) 0))
		(##sys#setslot (##sys#slot bucket 0) 1 val)
		(loop (##sys#slot bucket 1)))))))

(define (symbolset-difference ls . lss)
  (let ((seen (make-my-hash-table (length ls))))
    (for-each (lambda (lst)
                (for-each (lambda (x) (my-hash-table-set! seen x #t)) lst))
              lss)
    (filter (lambda (x) (not (my-hash-table-ref seen x))) ls)))

;;;;;

(define (my-hash-table-delete! ht key)
  (let* ((k (fast-hash-symbol key (##sys#size ht)))
	 (ib (##sys#slot ht k)))
      (let loop ((bucket ib)
                 (prev #f))
	(if (eq? '() bucket)
	    (void)
	    (if (eq? key (##sys#slot (##sys#slot bucket 0) 0))
                (if prev
		    (##sys#setslot prev 1 (##sys#slot bucket 1))
                    (##sys#setslot ht k (##sys#slot bucket 1)))
		(loop (##sys#slot bucket 1) bucket))))))


(define (my-hash-table-walk ht fun)
  (let loop ((i (##sys#size ht)))
    (when (fx> i 0)
      (for-each (lambda (x)
                 (fun (##sys#slot x 0) (##sys#slot x 1)))
                (##sys#slot ht (fx- i 1)))
      (loop (fx- i 1)))))

(define (alist-copy x)
  (let lp ((x x)
           (res '()))
    (if (null? x)
        res
        (lp (cdr x) (cons (cons (car (car x)) (cdr (car x))) res)))))

(define (my-hash-table-copy ht)
  (let ((new-ht (make-my-hash-table (##sys#size ht))))
    (let loop ((i (##sys#size ht)))
      (when (fx> i 0)
        (##sys#setslot new-ht (fx- i 1) (alist-copy (##sys#slot ht (fx- i 1))))
        (loop (fx- i 1))))
    new-ht))

(define (my-hash-table-difference ht1 ht2)
  #;(let ((result (my-hash-table-copy ht1)))
    (my-hash-table-walk ht2 (lambda (k v)
                              (my-hash-table-delete! result k)))
    result)
  (let ((result (make-my-hash-table (##sys#size ht1))))
    (my-hash-table-walk ht2 (lambda (k v)
                              (when (my-hash-table-ref ht1 k)
                                (my-hash-table-set! result k v))))))

;;;;;;;;;;;;

;; For comparison, a bit strange
(define (srfi-69-hash-table-difference ht1 ht2)
  (let ((result (hash-table-copy ht1)))
    (hash-table-walk ht2 (lambda (k v)
                           (hash-table-delete! result k)))
    result))

;;;;;;;;;;;;

(print "# Benchmark run for " impl)
(print "# set size\trun time(ms)")

(let lp1 ((size (or requested-size 10)))
  (define lst1 (list-tabulate size (lambda (i) (string->symbol (conc "x" i)))))
  (define lst2 (list-tabulate size (lambda (i) (string->symbol (conc "y" i)))))

  (let ((start-time (current-process-milliseconds)))
    (let lp2 ((i 10000))
      (case impl
        ((lset)
         (lset-difference eq? lst1 lst2))
        ((slset)
         (slset-difference lst1 lst2))
        ((symbolset cached-symbolset)
         (when (eq? impl 'cached-symbolset)
           (set! symbol-cache? #t))
         (symbolset-difference lst1 lst2))
        ((hash-table cached-hash-table)
         (when (pair? lst1)
           (when (eq? impl 'cached-hash-table)
             (set! symbol-cache? #t))
           (let ((ht1 (make-my-hash-table size))
                 (ht2 (make-my-hash-table size)))
             (begin
               (for-each (lambda (x) (my-hash-table-set! ht1 x #t)) lst1)
               (for-each (lambda (x) (my-hash-table-set! ht2 x #t)) lst2)
               (set! lst1 ht1)
               (set! lst2 ht2))))
         (my-hash-table-difference lst1 lst2))
        ((srfi-69 cached-srfi-69)
         (when (pair? lst1)
           (when (eq? impl 'cached-srfi-69)
             (set! symbol-cache? #t))
           (let ((ht1 (make-hash-table eq? (if (eq? impl 'cached-srfi-69) hash-symbol symbol-hash) size))
                 (ht2 (make-hash-table eq? (if (eq? impl 'cached-srfi-69) hash-symbol symbol-hash) size)))
             (for-each (lambda (x) (hash-table-set! ht1 x #t)) lst1)
             (for-each (lambda (x) (hash-table-set! ht2 x #t)) lst2)
             (set! lst1 ht1)
             (set! lst2 ht2)))
         (srfi-69-hash-table-difference lst1 lst2))
        (else (error "Unknown impl" impl)))
      (unless (zero? i)
        (lp2 (sub1 i))))

    (let* ((end-time (current-process-milliseconds))
           (total-ms (- end-time start-time)))
      (print size "\t" total-ms)
      (flush-output)
      ;; Run up to 10s, or a set size of 3000, whichever comes first
      (unless (or requested-size
                  (> total-ms 10000)
                  (> size 3000))
        (lp1 (+ size 100))))))
