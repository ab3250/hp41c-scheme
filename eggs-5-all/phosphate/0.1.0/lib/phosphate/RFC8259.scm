(define whitespace/p
  (discard/p
   (many/p (discard/p (one-of/p '(#\space #\tab #\newline #\return))))))

(define true/p (and/p (==seq/p "true")
                      (return/p #t)))

(define false/p (and/p (==seq/p "false")
                       (return/p #f)))

(define null/p (and/p (==seq/p "null")
                      (return/p 'null)))
;;; ;;;;;;;
;;; Numbers
;;; ;;;;;;;

(define digit/p
  (one-of/p '(#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)))

(define number/p
  (case-lambda
    (() (number/p #f))
    ((max-of-part)
     (lv/p (((dto dict dyn) expose/p)
            ((sign) (or/p (==/p #\-)
                          (return/p #\+)))
            ((int) (cond/p
                    ((==/p #\0) (return/p '(#\0)))
                    (else (many/p digit/p
                                  `((min . 1)
                                    (max . ,max-of-part))))))
            ((frac) (cond/p
                     ((==/p #\.)
                      (as-error/p 'no-digits-after-frac
                                  (many/p digit/p
                                          `((min . 1)
                                            (max . ,max-of-part)))))
                     (else (return/p '()))))
            ((expsign exp)
             (cond/p
              ((one-of/p '(#\E #\e))
               (lv/p (((sign) (or/p (==/p #\+)
                                    (==/p #\-)
                                    (return/p #\+)))
                      ((exp)
                       (as-error/p 'no-digits-after-e
                                   (many/p digit/p
                                           `((min . 1)
                                             (max . ,max-of-part))))))
                 (return/p sign exp)))
              (else (return/p #\+ '())))))
       (return/p (string->number
                  (list->string (append (list sign)
                                        int
                                        (if (null? frac)
                                            '()
                                            (cons #\. frac))
                                        (if (null? exp)
                                            '()
                                            (cons #\e
                                                  (cons expsign exp)))))))))))

(define delimits-number/p
  (lookahead/p (one-of/p '(#\space #\tab #\newline #\return
                                   #\{ #\} #\[ #\] #\,))))

(define start-number/p
  (lookahead/p (or/p digit/p (==/p #\-))))

;;; ;;;;;;;
;;; Strings
;;; ;;;;;;;

(define string/p
  (case-lambda
    (() (string/p 0))
    ((min) (string/p min #f))
    ((min max)
     (lv/p (((ignored) (==/p #\"))
            ((data) (many/p char/p
                            `((min . ,min) (max . ,max))))
            ((data) (as-error/p 'expected-end-of-string
                                (and/p (==/p #\")
                                       (return/p data))
                                data)))
       (return/p (list->string data))))))

(define (as-string/p input)
  (let ((l (string-length input)))
    (lv/p (((s) (string/p l l)))
      (if (equal? s input)
          (return/p s)
          fail/p))))

(define unescaped/p
  (satisfy/p (lambda (x)
               (or (char<=? #\x20 x #\x21)
                   (char<=? #\x23 x #\x5B)
                   (char>=? x #\x5D)))))

(define hex/p
  (one-of/p '(#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9
                  #\A #\B #\C #\D #\E #\F
                  #\a #\b #\c #\d #\e #\f)))

(define hex4/p
  (lv/p (((lst) (many/p hex/p '((min . 4) (max . 4)))))
    (return/p (string->number (list->string lst) 16))))

(define (high-surrogate? x)
  (<= #xD800 x #xDBFF))
(define (low-surrogate? x)
  (<= #xDC00 x #xDFFF))

(define (merge high low)
  ;; For want of an R6RS
  (integer->char (+ #x10000
                    (modulo low #x400)
                    (* (modulo high #x400) #x400))))

(define UTF16*/p
  (lv/p (((dto dict dyn) expose/p)
         ((e1)
          (handle-errors/p hex4/p
            (#f (lambda (k dto dict . rest)
                  ((error/p 'invalid-unicode-escape) dto dict dyn))))))
    (cond
      ((high-surrogate? e1)
       (or/p (lv/p (((e2) (and/p (==seq/p "\\u") hex4/p)))
               (if (low-surrogate? e2)
                   (return/p (merge e1 e2))
                   fail/p))
             (error/p 'lone-surrogate e1)))
      ((low-surrogate? e1)
       (error/p 'lone-surrogate e1))
      (else (return/p (integer->char e1))))))

(define UTF16/p
  (and/p (==seq/p "\\u") UTF16*/p))

(define escaped/p
  (and/p (==/p #\\)
         (cond/p
          ((one-of/p '(#\\ #\/ #\")))
          ((==/p #\t) (return/p #\tab))
          ((==/p #\n) (return/p #\newline))
          ((==/p #\r) (return/p #\return))
          ((==/p #\f) (return/p #\x0C))
          ((==/p #\u) UTF16*/p)
          (else (error/p 'unknown-escape)))))

(define char/p (or/p unescaped/p escaped/p))

;;; ;;;;;;;
;;; Objects
;;; ;;;;;;;

(define object/p
  (case-lambda
    ((key/p value/p) (object/p key/p value/p 0))
    ((key/p value/p min) (object/p key/p value/p min #f))
    ((key/p value/p min max)
     (let ((pair/p
            (lv/p (((key) key/p)
                   (() (and/p whitespace/p
                              (as-error/p 'expected-key-separator
                                          (==/p #\:))
                              whitespace/p))
                   ((value) (as-error/p 'expected-value
                                        value/p
                                        key)))
              (return/p (cons key value)))))
       (lv/p (((ignored) (==/p #\{))
              (() whitespace/p)
              ((pairs) (many-until/p pair/p
                                     (and/p whitespace/p
                                            (==/p #\}))
                                     `((min . ,min)
                                       (too-little-error . object-too-small)
                                       (expected-sep-or-end-error
                                        . expected-comma-or-end-of-object)
                                       (expected-end-error
                                        . expected-end-of-object)
                                       (expected-after-sep-error
                                        . expected-value-after-sep-in-object)
                                       (max . ,max)
                                       (sep/p . ,(and/p whitespace/p
                                                        (==/p #\,)
                                                        whitespace/p)))))
              (() whitespace/p))
         (return/p pairs))))))

(define (object-dict/p string/p key-dto key-dict)
  (let ((len (dict-size key-dto key-dict)))
    (and/p (==/p #\{)
           whitespace/p
           (let loop ((key-dict key-dict)
                      (start? #t)
                      (acc '()))
             (if (dict-empty? key-dto key-dict)
                 (let ((acc (reverse acc)))
                   (and/p whitespace/p
                          (as-error/p 'expected-end-of-object
                                      (and/p (==/p #\})
                                             (return/p acc))
                                      acc)))
                 (lv/p ((() (if start?
                                (return/p)
                                (and/p whitespace/p
                                       (as-error/p
                                        'object-too-small
                                        (==/p #\,)
                                        len len acc)
                                       whitespace/p)))
                        ((key) string/p)
                        (() (and/p whitespace/p
                                   (as-error/p 'expected-key-separator
                                               (==/p #\:))
                                   whitespace/p)))
                   (dict-ref key-dto key-dict key
                             (lambda ()
                               (error/p 'unexpected-key key acc))
                             (lambda (val/p)
                               (lv/p (((val) (as-error/p
                                              'unexpected-value
                                              val/p
                                              key)))
                                 (loop (dict-delete! key-dto key-dict key)
                                       #f
                                       (cons (cons key val) acc)))))))))))

(define (object*/p string/p . parsers)
  (object-dict/p string/p
                 equal-alist-dto
                 (if (null? parsers)
                     '()
                     (apply dict-set! equal-alist-dto '() parsers))))

;;; ;;;;;;
;;; Arrays
;;; ;;;;;;

(define array/p
  (case-lambda
    ((value/p) (array/p value/p 0))
    ((value/p min) (array/p value/p min #f))
    ((value/p min max)
     (lv/p (((ignored) (==/p #\[))
            (() whitespace/p)
            ((values) (many-until/p value/p
                                    (and/p whitespace/p
                                           (==/p #\]))
                                    `((min . ,min)
                                      (max . ,max)
                                      (too-little-error . array-too-small)
                                      (expected-sep-or-end-error
                                       . expected-comma-or-end-of-array)
                                      (expected-end-error
                                       . expected-end-of-array)
                                      (expected-after-sep-error
                                       . expected-value-after-sep-in-array)
                                      (sep/p . ,(and/p whitespace/p
                                                       (==/p #\,)
                                                       whitespace/p)))))
            (() whitespace/p))
       (return/p (list->vector values))))))

(define (array*/p . values)
  (lv/p (((ignored) (==/p #\[))
         ((len) (return/p (length values)))
         (() whitespace/p))
    (let loop ((values values)
               (start? #t)
               (acc '()))
      (if (null? values)
          (let ((r (list->vector (reverse acc))))
            (and/p whitespace/p
                   (as-error/p 'expected-end-of-array
                               (and/p (==/p #\])
                                      (return/p r))
                               r)))
          (lv/p ((() (if start?
                         whitespace/p
                         (and/p whitespace/p
                                (as-error/p 'expected-array-separator
                                            (==/p #\,)
                                            len len acc)
                                whitespace/p)))
                 (() whitespace/p)
                 ((value) (as-error/p 'unexpected-array-value
                                      (car values))))
            (loop (cdr values) #f (cons value acc)))))))

;;; ;;;;;;;;;;;;;;;;;;;;;
;;; Regular JSON objects.
;;; ;;;;;;;;;;;;;;;;;;;;;
;;; 
;;; A trick: `lv/p` creates a lambda, so `RFC8259/p` can be
;;; referred to inside of the body. 

(define RFC8259/p
  (lv/p ((() whitespace/p))
    (or/p true/p
          false/p
          null/p
          (cond/p
           ((lookahead/p start-number/p) (number/p))
           ((lookahead/p (==/p #\")) (string/p))
           ((lookahead/p (==/p #\{))
            (object/p (string/p) RFC8259/p))
           ((lookahead/p (==/p #\[))
            (array/p RFC8259/p))))))