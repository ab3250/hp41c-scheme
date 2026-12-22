(define-syntax let
  ;; Named let needs to be modified to use lazy lambda
  (syntax-rules ()
    ((let ((formal expr) ...) body ...)
     (r7rs:let ((formal expr) ...) body ...))
    ((let name ((formal expr) ...) body ...)
     (letrec ((name (lambda (formal ...) body ...)))
       (name expr ...)))))

(define-syntax if
  (syntax-rules ()
    ((if x y ...) (delay-force (r7rs:if (! x) y ...)))))

(define-syntax cond
  (syntax-rules (else =>)
    ((cond "iter" (else result1 result2 ...))
     (let () result1 result2 ...))
    ((cond "iter" (test => result))
     (let ((temp test))
       (if temp (result temp))))
    ((cond "iter" (test => result) clause1 clause2 ...)
     (let ((temp test))
       (if temp
           (result temp)
           (cond "iter" clause1 clause2 ...))))
    ((cond "iter" (test)) test)
    ((cond "iter" (test) clause1 clause2 ...)
     (let ((temp test))
       (if temp
           temp
           (cond "iter" clause1 clause2 ...))))
    ((cond "iter" (test result1 result2 ...))
     (if test (let () result1 result2 ...)))
    ((cond "iter" (test result1 result2 ...)
           clause1 clause2 ...)
     (if test
         (let () result1 result2 ...)
         (cond "iter" clause1 clause2 ...)))
    ((cond clauses ...)
     (delay-force (cond "iter" clauses ...)))))

(define-syntax case
  ;; TODO: fix with delay-force
  (syntax-rules (else =>)
    ((case (key ...) clauses ...)
     (let ((atom-key (key ...)))
       (case atom-key clauses ...)))
    ((case key (else => result))
     (result key))
    ((case key (else result1 result2 ...))
     (let () result1 result2 ...))
    ((case key ((atoms ...) result1 result2 ...))
     (if (memv key '(atoms ...))
         (let () result1 result2 ...)))
    ((case key
       ((atoms ...) => result))
     (if (memv key '(atoms ...))
         (result key)))
    ((case key
       ((atoms ...) => result)
       clause clauses ...)
     (if (memv key '(atoms ...))
         (result key)
         (case key clause clauses ...)))
    ((case key
       ((atoms ...) result1 result2 ...)
       clause clauses ...)
     (if (memv key '(atoms ...))
         (let () result1 result2 ...)
         (case key clause clauses ...)))))

(define-syntax and
  (syntax-rules ()
    ((and x ...) (delay-force (r7rs:and (! x) ...)))))

(define-syntax or
  (syntax-rules ()
    ((or x ...) (delay-force (r7rs:or (! x) ...)))))

(define-syntax when
  (syntax-rules ()
    ((when pred x ...) (delay-force (r7rs:when (! pred) x ...)))))

(define-syntax unless
  (syntax-rules ()
    ((unless pred x ...) (delay-force (r7rs:unless (! pred) x ...)))))

(define-syntax define-record-type
  (syntax-rules ()
    ((_ name (cstr field ...) predicate (field accessor) ...)
     (define-record-type "tmps" name
       (cstr cstr-tmp)
       (predicate predicate-tmp)
       ()
       ((field accessor) ...)))
    ((_ "tmps" name _c _? (tmps ...) ((field accessor) rest ...))
     (define-record-type "tmps" name _c _? ((tmp field accessor) tmps ...) (rest ...)))
    ((_ "tmps" name (cstr cstr-tmp) (predicate predicate-tmp)
        ((accessor-tmp field accessor) ...) ())
     (r7rs:begin
      (r7rs:define-record-type name
                               (cstr-tmp field ...)
                               predicate-tmp
                               (field accessor-tmp) ...)
      (define-wrappers-for-lazy ((cstr field ...) cstr-tmp))
      (define-wrappers-from-strict
          ;; Record type
        ((predicate x) predicate-tmp)
        ((accessor x) accessor-tmp) ...)))))

(define (apply proc . arguments) (r7rs:apply r7rs:apply (! proc) arguments))

(define (error message . irritants)
  (r7rs:apply r7rs:error message irritants))

(r7rs:define (!list list)
             (let loop ((list (! list))
                        (acc '()))
               (if (null? list)
                   (reverse acc)
                   (loop (! (cdr list)) (cons (car list) acc)))))

;;; Equivalence procedures

(define (floor/ x y)
  (r7rs:let-values (((r1 r2) (r7rs:floor/ (! x) (! y))))
                   (r7rs:list x y)))
(define (truncate/ x y)
  (r7rs:let-values (((r1 r2) (r7rs:truncate/ (! x) (! y))))
                   (r7rs:list x y)))

(define (exact-integer-sqrt x y)
  (r7rs:let-values (((r1 r2) (r7rs:exact-integer-sqrt (! x))))
                   (r7rs:list r1 r2)))

(define-wrappers-from-strict
    ;; Equivalence procedures
  ((eq? x y) r7rs:eq?)
  ((eqv? x y) r7rs:eqv?)
  ((equal? x y) r7rs:equal?)
  ;; Numbers
  ((number? x) r7rs:number?)
  ((complex? x) r7rs:complex?)
  ((real? x) r7rs:real?)
  ((rational? x) r7rs:rational?)
  ((integer? x) r7rs:integer?)
  ((exact? x) r7rs:exact?)
  ((inexact? x) r7rs:inexact?)
  ((exact-integer? x) r7rs:exact-integer?)
  ((negative? x) r7rs:negative?)
  ((positive? x) r7rs:positive?)
  ((zero? x) r7rs:zero?)
  ((odd? x) r7rs:odd?)
  ((even? x) r7rs:even?)
  (max r7rs:max)
  (min r7rs:min)
  (+ r7rs:+)
  (- r7rs:-)
  (* r7rs:*)
  (/ r7rs:/)
  ((abs x) r7rs:abs)
  ((floor-quotient x y) r7rs:floor-quotient)
  ((floor-remainder x y) r7rs:floor-remainder)
  ((truncate-quotient x y) r7rs:truncate-quotient)
  ((truncate-remainder x y) r7rs:truncate-remainder)
  ((quotient x y) r7rs:quotient)
  ((remainder x y) r7rs:remainder)
  ((modulo x y) r7rs:modulo)
  (gcd r7rs:gcd)
  (lcm r7rs:lcm)
  ((numerator x) r7rs:numerator)
  ((denominator x) r7rs:denominator)
  ((floor x) r7rs:floor)
  ((ceiling x) r7rs:ceiling)
  ((truncate x) r7rs:truncate)
  ((round x) r7rs:round)
  ((rationalize x y) r7rs:rationalize)
  ((square x) r7rs:square)
  ((expt x y) r7rs:expt)
  ((inexact x) r7rs:inexact)
  ((exact x) r7rs:exact)
  (number->string r7rs:number->string)
  (string->number r7rs:string->number)
  ;; Booleans
  ((boolean? x) r7rs:boolean?)
  ((not x) r7rs:not)
  ;; Lists and pairs
  ((car x) r7rs:car)
  ((cdr x) r7rs:cdr)
  ((null? x) r7rs:null?)
  ((pair? x) r7rs:pair?)
  ;; Symbols
  ((symbol? x) r7rs:symbol?)
  ((symbol->string x) r7rs:symbol->string)
  ((string->symbol x) r7rs:string->symbol)
  ;; Chars
  ((char? x) r7rs:char?)
  ((char->integer c) r7rs:char->integer)
  ((integer->char c) r7rs:integer->char)
  ;; Strings
  ((string? x) r7rs:string?)
  (make-string r7rs:make-string)
  (string r7rs:string)
  ((string-length s) r7rs:string-length)
  ((string-ref s k) r7rs:string-ref)
  ((substring string start end) r7rs:substring)
  (string-append r7rs:string-append)
  (string->list r7rs:string->list)
  (string-copy r7rs:string-copy)
  ;; Vectors
  ((vector? k) r7rs:vector?)
  ((vector-length k) r7rs:vector-length)
  ((vector-ref k n) r7rs:vector-ref)
  (vector->string r7rs:vector->string)
  (string->vector r7rs:string->vector)
  (vector-copy r7rs:vector-copy)
  (vector-append r7rs:vector-append)
  ;; Bytevectors
  ((bytevector? k) r7rs:bytevector?)
  (make-bytevector r7rs:make-bytevector)
  (bytevector r7rs:bytevector)
  ((bytevector-length x) r7rs:bytevector-length)
  (bytevector-copy r7rs:bytevector-copy)
  (bytevector-append r7rs:bytevector-append)
  (utf8->string r7rs:utf8->string)
  (string->utf8 r7rs:string->utf8)
  ;; Control feature
  ((procedure? x) r7rs:procedure?)
  (string-map r7rs:string-map)
  ;; Exceptions (very limited)
  ((error-object? x) r7rs:error-object?)
  ((error-object-message x) r7rs:error-object-message)
  ((error-object-irritants x) r7rs:error-object-irritants)
  ((read-error? x) r7rs:read-error?)
  ((file-error? x) r7rs:file-error?)
  ;; Ports
  ((eof-object) r7rs:eof-object)
  ((eof-object? x) r7rs:eof-object?))

(define-binary-wrapper
    ;; Numbers
  (= r7rs:=)
  (< r7rs:<)
  (> r7rs:>)
  (<= r7rs:<=)
  (>= r7rs:>=)
  (boolean=? r7rs:boolean=?)
  ;; Symbols
  (symbol=? r7rs:symbol=?)
  ;; Chars
  (char=? r7rs:char=?)
  (char<? r7rs:char<?)
  (char<=? r7rs:char<=?)
  (char>? r7rs:char>?)
  (char>=? r7rs:char>=?)
  ;; Strings
  (string=? r7rs:string=?)
  (string<? r7rs:string<?)
  (string<=? r7rs:string<=?)
  (string>? r7rs:string>?)
  (string>=? r7rs:string>=?)
  (vector-map r7rs:vector-map))

(define-wrappers-for-lazy
    ;;; Lists and pairs
  ((cons x y) r7rs:cons)
  (list r7rs:list)
  (vector r7rs:vector))

;;; Lists and pairs

(define (caar x) (car (car x)))
(define (cadr x) (car (cdr x)))
(define (cdar x) (cdr (car x)))
(define (cddr x) (cdr (cdr x)))

(define (list? x)
  (cond
    ((null? x) #t)
    ((pair? x) (list? (cdr x)))
    (else #f)))

(define (ensure-exact-positive-integer k)
  (unless (or (and (number? k) (= k +inf.0))
              (and (exact-integer? k) (positive? k)))
    (error "not a positive integer" k)))

(define make-list
  (case-lambda
    ((k) (make-list k #f))
    ((k fill)
     (seq (ensure-exact-positive-integer k)
          (let loop ((k k))
            (if (zero? k)
                '()
                (cons fill (loop (- k 1)))))))))

(define (length list)
  (let loop ((list list)
             (i 0))
    (cond
      ((pair? list) (loop (cdr list) (! (+ i 1))))
      ((null? list) i)
      (else (error "not a list" list)))))

(define append
  (case-lambda
    (() '())
    ((x) x)
    ((x . y)
     (let loop ((x x))
       (cond
         ((pair? x) (cons (car x) (loop (cdr x))))
         ((null? x) (apply append y))
         (else (error "invalid value" x)))))))

(define (reverse x)
  (let loop ((x x) (a '()))
    (cond
      ((null? x) a)
      ((pair? x) (loop (cdr x) (cons (car x) a)))
      (else (error "not a pair" x)))))

(define (list-tail list n)
  (unless (and (exact-integer? n) (not (negative? n)))
    (error "n must be a non-negative exact finite integer" n))
  (let loop ((list list) (n n))
    (if (zero? n)
        list
        (seq list
             (loop (cdr list) (- n 1))))))

(define (list-ref list n)
  (car (list-tail list n)))

(define member
  (case-lambda
    ((obj list) (member obj list equal?))
    ((obj list equal?)
     (let loop ((list list))
       (cond
         ((null? list) #f)
         ((not (pair? list) (error "not a pair" list)))
         ((equal? (car list) obj) list)
         (else (loop (cdr list))))))))

(define (memq obj list) (member obj list eq?))
(define (memv obj list) (member obj list eqv?))

(define assoc
  (case-lambda
    ((obj list) (assoc obj list equal?))
    ((obj list equal?)
     (let loop ((list list))
       (cond
         ((null? list) #f)
         ((not (pair? list) (error "not a pair" list)))
         ((equal? (caar list) obj) (car list))
         (else (loop (cdr list))))))))

(define (assq obj list) (assoc obj list eq?))
(define (assv obj list) (assoc obj list eqv?))

(define (any-null? lists)
  (cond
    ((null? lists) #f)
    ((null? (car lists)) #t)
    (else (any-null? (cdr lists)))))

(define map
  (case-lambda
    ((f list)
     (let loop ((list list))
       (if (null? list)
           '()
           (cons (f (car list)) (loop (cdr list))))))
    ((f . lists)
     (let loop ((lists lists))
       (if (any-null? lists)
           '()
           (cons (apply f (map car lists))
                 (loop (map cdr lists))))))))

;;; list->string

(define (list->string list) (r7rs:list->string (!list list)))

;;; Vectors

(define make-vector
  (case-lambda
    ((k) (make-vector k #f))
    ((k fill) (r7rs:make-vector (! k) fill))))

(define (list->vector list)
  (r7rs:list->vector (!list list)))

