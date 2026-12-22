;;; TODO: Provably infinite lists.
;;; 
;;; Provable infinities are distinct data types than cons cells that can
;;; still be car and cdr'd, along with all of the other operations. A
;;; provably infinite pair is a list that is append to itself forever,
;;; except that unlike truly infinite lists (like the naturals), it is
;;; marked as infinite.
;;; 
;;; This should probably be in a separate library.

;;; Constructors

(define (xcons x y) (cons y x))

(define cons*
  (case-lambda
    ((x) x)
    ((x y . rest) (cons x (apply cons* y rest)))))

(define (list-tabulate n init-proc)
  (unless (and (number? n)
               (or (= n +inf.0)
                   (and (positive? n) (exact-integer? n))))
    (error "invalid list-tabulate length" n))
  (let loop ((i 0))
    (if (= i n)
        '()
        (cons (init-proc i) (loop (+ i 1))))))

(define (circular-list first . elements)
  (define total (cons first elements))
  (let loop ((elements total))
    (if (null? elements)
        (loop total)
        (cons (car elements) (loop (cdr elements))))))

(define iota
  (case-lambda
    ((count) (iota count 0))
    ((count start) (iota count start 1))
    ((count start step)
     (unless (and (number? count) (number? start) (number? step)
                  (or (= +inf.0 count)
                      (positive? count) (exact-integer? count))
                  (positive? start) (exact-integer? start)
                  (positive? step) (exact-integer? step))
       (error "invalid arguments" count start step))
     (let loop ((i 0) (el start))
       (if (= i count)
           '()
           (cons el (loop (+ i 1)
                          (! (+ el step)))))))))

;;; Predicates

(define (not-pair? x) (not (pair? x)))
(define null-list? list?)
(define proper-list? list?)
(define (dotted-list? x)
  (or (not-pair? x) (and (pair? x) (dotted-list? (cdr x)))))

(define list=
  (case-lambda
    ((=) #t)
    ((= l1) #t)
    ((= l1 l2)
     (cond
       ((and (null? l1) (null? l2)) #t)
       ((not (and (pair? l1) (pair? l2))) #f)
       ((= (car l1) (car l2))
        => (lambda (res)
             (if (and (null? (cdr l1) (cdr l2)))
                 res
                 (list= (cdr l1) (cdr l2)))))
       (else #f)))
    ((= l1 l2 . l-rest)
     (and (list= l1 l2)
          (apply list= l2 l-rest)))))

;;; Selectors

(define first car)
(define second cadr)
(define (third x) (list-ref x 3))
(define (fourth x) (list-ref x 4))
(define (fifth x) (list-ref x 5))
(define (sixth x) (list-ref x 6))
(define (seventh x) (list-ref x 7))
(define (eighth x) (list-ref x 8))
(define (ninth x) (list-ref x 9))
(define (tenth x) (list-ref x 10))

(define (take x i)
  (unless (and (exact-integer? i) (>= i 0))
    (error "invalid number" i))
  (let loop ((x x) (i i))
    (cond
      ((zero? i) '())
      ((null? x) (error "list too short" x))
      (else (cons (car x) (loop (cdr x) (- i 1)))))))

(define drop list-tail)

(define (take-right x i) (drop x (- (length x) i)))
(define (drop-right x i) (take x (- (length x) i)))
(define drop-right! drop-right)

(define (last x) (car (last-pair x)))
(define (last-pair x) (take-right x 1))

(define (split-at x i) (list (take x i) (drop x i)))
(define split-at! split-at)

;;; Misc

(define (length>=? list n)
  (let loop ((list list) (n n))
    (cond
      ((not (positive? n)) #t)
      ((not-pair? list) #f)
      (else (length>=? (cdr list) (- n 1))))))

(define (length>? list n)
  (and (not (= n +inf.0))
       (length>=? list (+ n 1))))

(define (length<=? list n)
  (or (= n +inf.0)
      (let loop ((list list) (n n))
        (and (not (negative? n))
             (or (not-pair? list)
                 (length<=? (cdr list) (- n 1)))))))

(define (length<? list n)
  (or (= n +inf.0)
      (length<=? list (- n 1))))

(define (length=? list n)
  (and (length>=? list n) (length<=? list n)))

(define (concatenate ll)
  (let loop ((ll ll))
    (cond
      ((null? ll) ll)
      ((not-pair? ll) (error "not a proper list of lists" ll))
      ((null? (cdr ll)) (car ll))
      (else (let loop* ((x (car ll)))
              (cond
                ((null? x) (loop (cdr ll)))
                ((not-pair? x) (error "not a proper list" x))
                (else (cons (car x) (loop* (cdr x))))))))))
(define concatenate! concatenate)
(define append! append)
(define reverse! reverse)

(define (append-reverse rev-head tail)
  (append (reverse rev-head) tail))
(define append-reverse! append-reverse)

(define (zip . lists) (apply map list lists))
(define (unzip lists)
  (if (any null? lists)
      '()
      (cons (map car lists) (unzip (map cdr lists)))))

(define (count pred l1 . lists)
  (let loop ((lists (cons l1 lists))
             (count 0))
    (cond
      ((any null? lists) count)
      ((apply pred lists) (loop (map cdr lists)
                                (! (+ count 1))))
      (else (loop (map cdr lists) count)))))

;;; Fold, unfold, and map

(define (%fold eager? kons knil . lists)
  (cond
    ((any null? lists) knil)
    (else (%fold eager? kons
                 (apply kons (append (map car lists)
                                     (list (if eager?
                                               (! knil)
                                               knil))))
                 (map cdr lists)))))

(define (fold kons knil . lists)
  (apply %fold #f kons knil lists))

(define (fold! kons knil . lists)
  (apply %fold #t kons knil lists))

(define (fold-right kons knil . lists)
  (cond
    ((any null? lists) knil)
    (else (apply kons
                 (append (map car lists)
                         (list (apply fold-right
                                      kons
                                      knil
                                      (map cdr lists))))))))

(define (reduce f ridentity list)
  (if (null? list)
      ridentity
      (fold f (car list) (cdr list))))

(define (reduce! f ridentity list)
  (if (null? list)
      ridentity
      (fold! f (car list) (cdr list))))

(define (reduce-right f ridentity list)
  (cond
    ((null? list) ridentity)
    ((length=? list 1) (list-ref list 0))
    (else (fold-right f (car list) (cdr list)))))

(define unfold
  (case-lambda
    ((p f g seed) (unfold p f seed (lambda (x) '())))
    ((p f g seed tail-gen)
     (if (p seed)
         (tail-gen seed)
         (cons (f seed) (unfold p f g (g seed) tail-gen))))))

(define unfold-right
  (case-lambda
    ((p f g seed) (unfold-right p f g seed '()))
    ((p f g seed tail)
     (let lp ((seed seed) (lis tail))
       (if (p seed)
           lis
           (lp (g seed) (! (cons (f seed) lis))))))))

(define (append-map f . lists)
  (apply append (apply map f lists)))
(define append-map! append-map)

(define (filter-map f . lists)
  (filter (lambda (x) x) (apply map f lists)))

;;; Filtering and partitioning

(define (filter pred x)
  (cond
    ((and (pair? x) (pred (car x)))
     (cons (car x) (filter pred (cdr x))))
    ((pair? x) (filter pred (cdr x)))
    (else x)))
(define filter! filter)

(define (remove pred x) (filter (lambda (x) (not (pred x))) x))
(define remove! remove)


(define (partition pred list)
  (list (filter pred list) (filter (lambda (x) (not (pred x))) list)))
(define partition! partition)

(define (find pred list)
  (cond
    ((not-pair? list) #f)
    ((pred (car list)) (car list))
    (else (find pred (cdr list)))))

(define (find-tail pred list)
  (cond
    ((not-pair? list) #f)
    ((pred (car list)) list)
    (else (find-tail pred (cdr list)))))

(define (take-while pred list)
  (cond
    ((not-pair? list) '())
    ((pred (car list))
     (cons (car list) (take-while pred (cdr list))))
    (else (take-while pred (cdr list)))))
(define take-while! take-while)

(define (drop-while pred list)
  (cond
    ((not-pair? list) list)
    ((pred (car list)) (drop-while pred (cdr list)))
    (else list)))

(define (span pred x)
  (list (take-while pred x) (drop-while pred x)))
(define span! span)
(define (break pred x) (span (lambda (x) (not (pred x))) x))
(define break! break)

(define (any-null? lists)
  (cond
    ((null? lists) #f)
    ((null? (car lists)) #t)
    (else (any-null? (cdr lists)))))

(define (any pred . lists)
  (let loop ((lists lists))
    (and (not (any-null? lists))
         (or (apply pred (map car lists))
             (loop (map cdr lists))))))

(define (every pred . lists)
  (let loop ((lists lists))
    (or (any null? lists)
        (let ((value (apply pred (map car lists)))
              (next (map cdr lists)))
          (if (any null? next)
              value
              (loop next))))))

(define (list-index pred . lists)
  (let loop ((lists lists)
             (i 0))
    (and (not (any null? lists))
         (if (apply pred (map car lists))
             i
             (loop (map cdr lists) (! (+ i 1)))))))

(define delete
  (case-lambda
    ((x list) (delete x list equal?))
    ((x list =) (remove (lambda (y) (= x y)) list))))
(define delete! delete)

(define delete-duplicates
  (case-lambda
    ((list) (delete-duplicates list equal?))
    ((list =)
     (let loop ((list list) (found '()))
       (cond
         ((not-pair? list) list)
         ((member (car list) found equal?)
          (loop (cdr list) found))
         (else (cons (car list)
                     (loop (cdr list) (cons (car list) found)))))))))
(define delete-duplicates! delete-duplicates)

(define (list-set list n val)
  (unless (and (exact-integer? n) (not (negative? n)))
    (error "not a non-negative exact integer" n))
  (let loop ((list list) (n n))
    (cond
      ((not-pair? list) (error "list truncated" list n val))
      ((zero? n) (cons val (cdr list)))
      (else (cons (car list) (loop (cdr list) (- n 1)))))))

(define map! map)

(define (alist-cons k v a) (cons (cons k v) a))
(define (alist-copy x)
  (if (null? x)
      x
      (cons (cons (caar x) (cdar x)) (alist-copy (cdr x)))))

(define alist-delete
  (case-lambda
    ((k a) (alist-delete k a equal?))
    ((k a =)
     (if (null? a)
         a
         (let ((key2 (caar a)))
           (if (= k key2)
               (cons (car a) (alist-delete k (cdr a) =))
               (alist-delete k (cdr a) =)))))))

(define alist-delete! alist-delete)

(define (list-iterate proc base)
  (let ((new (proc (! base))))
    (cons new (list-iterate proc new))))
