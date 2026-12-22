(define-syntax test-parses
  (syntax-rules ()
    ((_ name (returned ...) parser input)
     (test-group name
       (let ((dict #f) (rest #f))
         (test-assert "parses"
                      (let-values (((%dict . %rest)
                                    (parse (phosphate-dto)
                                           (char-sequence->dict name input)
                                           (phosphate-empty-dict)
                                      parser
                                      (#t (lambda (k dto dict subdyn . rest)
                                            (apply values dict rest))))))
                        (set! dict %dict)
                        (set! rest %rest)
                        #t))
         (test-assert "dictionary?"
                      (begin
                        (test-result-set! (test-runner-current)
                                          'dict dict)
                        (dictionary? (phosphate-dto) dict)))
         (test-equal "returned"
                     (list returned ...)
                     (and rest
                          (letrec ((rmap
                                    (lambda (x)
                                      (cond
                                        ((procedure? x) '<procedure>)
                                        ((pair? x) (map rmap x))
                                        (else x)))))
                            (rmap rest)))))))))

(define-syntax test-not-parses
  (syntax-rules ()
    ((_ name parser input)
     (test-assert name
                  (call/cc
                   (lambda (return)
                     (parse (phosphate-dto)
                            (char-sequence->dict name input)
                            (phosphate-empty-dict)
                            parser
                       (#f (lambda (k dto dict subdyn mark . rest)
                             (return #t))))
                     #f))))))

(define (test-fail/p)
  (test-not-parses "fail/p" fail/p ""))

(define (test-return/p)
  (test-parses "nothing on EOF"
               ()
               (return/p)
               "")
  (test-parses "nothing with input"
               ()
               (return/p)
               "a")
  (test-parses "single value on EOF"
               ('x)
               (return/p 'x)
               "")
  (test-parses "single value with input"
               ('x)
               (return/p 'x)
               "a")
  (test-parses "multiple values on EOF"
               ('x 'y)
               (return/p 'x 'y)
               "")
  (test-parses "multiple values with input"
               ('x 'y)
               (return/p 'x 'y)
               "a"))

(define (test-ref/p)
  (test-equal "ref/p"
              "efgh"
              (let-values (((dict val)
                            (parse (phosphate-dto)
                                   (dict-set! (phosphate-dto)
                                              (char-sequence->dict "" "")
                                              'abcd
                                              "efgh")
                                   (phosphate-empty-dict)
                              (ref/p 'abcd))))
                val)))

(define (test-test/p)
  (test-parses "true" () (test/p #t) "")
  (test-not-parses "false" (test/p #f) ""))

(define (test-delay/p)
  (test-parses "single argument"
               (5)
               (delay/p 5)
               "")
  (test-parses "multiple arguments"
               (5 6 7 8)
               (delay/p 5 6 7 8)
               ""))

(define (test-eof/p)
  (test-parses "on EOF"
               ()
               eof/p
               "")
  (test-not-parses "not on EOF"
                   eof/p
                   "a"))

(define (test-satisfy/p)
  (test-parses "on char"
               (#\a)
               (satisfy/p (lambda (x) (eqv? x #\a)))
               "a")
  (test-not-parses "on EOF"
                   (satisfy/p (lambda (x) (eqv? x #\a)))
                   "")
  (test-parses "on non-matching"
               (#\b)
               (satisfy/p (lambda (x) (eqv? x #\b)))
               "b"))

(define (test-advance/p)
  (test-parses "single char then EOF"
               (#\a)
               advance/p
               "a")
  (test-parses "double char then EOF"
               (#\a)
               advance/p
               "ab")
  (test-not-parses "not successful"
                   advance/p
                   "")
  (test-parses "advance twice"
               (#\b)
               (and/p advance/p advance/p)
               "ab"))

(define (test-==/p)
  (test-parses "single"
               (#\a)
               (==/p #\a)
               "a")
  (test-not-parses "no match"
                   (==/p #\a)
                   "b")
  (test-not-parses "==/p, EOF"
                   (==/p #\a)
                   "")
  (test-parses "sequenced"
               (#\b)
               (and/p (==/p #\a)
                      (==/p #\b))
               "ab"))

(define (test-!==/p)
  (test-parses "!==/p, single"
               (#\b)
               (!==/p #\a)
               "b")
  (test-not-parses "!==/p, EOF"
                   (!==/p #\a)
                   "")
  (test-not-parses "!==/p, no match"
                   (!==/p #\a)
                   "a")
  (test-parses "sequenced"
               (#\b)
               (and/p (!==/p #\b)
                      (==/p #\b))
               "ab"))

(define (test-lv/p)
  (test-parses "single value then EOF"
               (#\a)
               (lv/p (((x) (==/p #\a))
                      (() eof/p))
                 (return/p x))
               "a")
  (test-not-parses "single value then EOF, fail"
                   (lv/p (((x) (==/p #\a))
                          (() eof/p))
                     (return/p x))
                   "ab")
  (test-parses "multiple values then EOF"
               (#\a #\b)
               (lv/p (((x) (==/p #\a))
                      ((y) (==/p #\b))
                      (() eof/p))
                 (return/p x y))
               "ab")
  (test-not-parses "multiple values then EOF, too short"
                   (lv/p (((x) (==/p #\a))
                          ((y) (==/p #\b))
                          (() eof/p))
                     (return/p x y))
                   "a")
  (test-not-parses "multiple values then EOF, too long"
                   (lv/p (((x) (==/p #\a))
                          ((y) (==/p #\b))
                          (() eof/p))
                     (return/p x y))
                   "abc")
  (test-parses "lv/p final parser step"
               (#\b)
               (lv/p (((x) (==/p #\a)))
                 (==/p #\b))
               "ab"))

(define (test-==seq/p)
  (test-parses "empty"
               ()
               (==seq/p "")
               "a")
  (test-parses "one char"
               ()
               (==seq/p "a")
               "a")
  (test-parses "multiple chars"
               ()
               (==seq/p "abc")
               "abc")
  (test-parses "matches with rest"
               ()
               (==seq/p "abc")
               "abcd")
  (test-not-parses "too short"
                   (==seq/p "abc")
                   "ab")
  (test-parses "composing"
               ()
               (lv/p ((() (==seq/p "abc"))
                      (() (==seq/p "def")))
                 (return/p))
               "abcdef"))

(define (test-one-of/p)
  (test-parses "one-of/p, first"
               (#\a)
               (one-of/p '(#\a #\b))
               "a")
  (test-parses "one-of/p, second"
               (#\b)
               (one-of/p '(#\a #\b))
               "b")
  (test-not-parses "one-of/p on EOF"
                   (one-of/p '(#\a #\b))
                   "")
  (test-not-parses "one-of/p fails"
                   (one-of/p '(#\a #\b))
                   "c"))

(define (test-values/p)
  (test-parses "values/p"
               (#\a #\b)
               (values/p (==/p #\a)
                         (==/p #\b))
               "ab")
  (test-not-parses "values/p fails"
                   (values/p (==/p #\a)
                             (==/p #\b))
                   "a"))

(define (test-and/p)
  (test-parses "with no arguments on EOF"
               ()
               (and/p)
               "")
  (test-parses "with no arguments on input"
               ()
               (and/p)
               "a")
  (test-parses "with a single argument"
               (#\a)
               (and/p (==/p #\a))
               "a")
  (test-parses "with two arguments"
               (#\b)
               (and/p (==/p #\a) (==/p #\b))
               "ab"))

(define (test-or/p)
  (test-parses "first success"
               (#\a)
               (or/p (==/p #\a) (==/p #\b))
               "a")
  (test-parses "second success"
               (#\b)
               (or/p (==/p #\a) (==/p #\b))
               "b")
  (test-not-parses "fail"
                   (or/p (==/p #\a) (==/p #\b))
                   "c")
  (test-parses "backtracks on failure"
               (#t)
               (or/p (==seq/p "abc")
                     (lv/p ((() (==seq/p "abd")))
                       (return/p #t)))
               "abd"))

(define (test-if/p)
  (test-parses "branch 1"
               (#\c)
               (if/p (==/p #\a)
                     (lambda ignored (==/p #\c))
                     (==/p #\b))
               "ac")
  (test-parses "branch 2"
               (#\b)
               (if/p (==/p #\a)
                     (lambda ignored (==/p #\c))
                     (==/p #\b))
               "b")
  (test-not-parses "neither branch"
                   (if/p (==/p #\a)
                         (lambda ignored (==/p #\c))
                         (==/p #\b))
                   "c"))

(define (test-cond/p)
  (test-parses "cond/p, branch 1"
               (#\b)
               (cond/p
                ((==/p #\a) (==/p #\b))
                ((==/p #\b) => (f) (lv/p (((g) (==/p #\c)))
                                     (return/p f g)))
                (else (==/p #\z)))
               "ab")
  (test-parses "cond/p, branch 2"
               (#\b #\c)
               (cond/p
                ((==/p #\a) (==/p #\b))
                ((==/p #\b) => (f) (lv/p (((g) (==/p #\c)))
                                     (return/p f g)))
                (else (==/p #\z)))
               "bc")
  (test-parses "cond/p, else"
               (#\z)
               (cond/p
                ((==/p #\a) (==/p #\b))
                ((==/p #\b) => (f) (lv/p (((g) (==/p #\c)))
                                     (values f g)))
                (else (==/p #\z)))
               "z"))

(define (test-error/p)
  (test-parses "error/p"
               ('error 1 2 3)
               (error/p 'error 1 2 3)
               ""))

(define (test-as-error/p)
  (test-parses "as-error/p"
               ('error 1 2 3)
               (as-error/p 'error fail/p 1 2 3)
               "")
  (test-parses "as-error/p without a failure"
               (#\a)
               (as-error/p error (==/p #\a))
               "a"))

(define (test-not/p)
  (test-parses "not/p, success"
               ()
               (not/p (==/p #\a))
               "b")
  (test-not-parses "not/p, fails"
                   (not/p (==/p #\b))
                   "b")
  (test-parses "not/p does not advance the input"
               ()
               (and/p (not/p (==/p #\a))
                      (==seq/p "bcd"))
               "bcd"))

(define (test-lookahead/p)
  (test-parses "lookahead/p, success"
               ()
               (and/p (lookahead/p (==/p #\a))
                      (==seq/p "abc"))
               "abc")
  (test-not-parses "lookahead/p, failure"
                   (and/p (lookahead/p (==/p #\b))
                          (==seq/p "bcd"))
                   "bcc"))

(define (test-many/p)
  (test-parses "zero"
               ('())
               (many/p (==/p #\a))
               "bbbb")
  (test-parses "one"
               ('(#\a))
               (many/p (==/p #\a))
               "abbb")
  (test-parses "four"
               ('(#\a #\a #\a #\a))
               (many/p (==/p #\a))
               "aaaabbbb")
  (test-parses "returns zero"
               ('())
               (many/p (==seq/p "abcd"))
               "abcdabcdabcd")
  (test-parses "lower limit"
               ('(#\a #\a))
               (many/p (==/p #\a) '((min . 2)))
               "aa")
  (test-parses "beyond lower limit"
               ('(#\a #\a #\a))
               (many/p (==/p #\a) '((min . 2)))
               "aaa")
  (test-parses "below lower limit with special mark"
               ('t 1 2 #f '(#\a) '<procedure>)
               (many/p (==/p #\a) '((min . 2)
                                    (too-little-error . t)))
               "ab")
  (test-parses "below lower limit, reinvoke"
               ('(#\a #\a #\a #\a #\a))
               (handle-errors/p
                   (many/p (==/p #\a) '((min . 2)
                                        (too-little-error . t)))
                 ('t (lambda (k dto dict dyn mark i min max acc loop)
                       (k (lambda ()
                            ((and/p (many/p (discard/p (!==/p #\a)))
                                    (loop acc i))
                             dto dict dyn))))))
               "abbbaaaab")
  (test-parses "between lower and upper limit"
               ('(#\a #\a))
               (many/p (==/p #\a) '((min . 2) (max . 4)))
               "aab")
  (test-parses "above upper limit"
               ('(#\a))
               (many/p (==/p #\a) '((min . 1) (max . 1)))
               "aaaaa")
  (test-parses "at upper limit"
               ('(#\a #\a #\a #\a))
               (many/p (==/p #\a) '((min . 4) (max . 4)))
               "aaaa")
  (test-parses "above upper limit, right next to"
               ('(#\a #\a #\a #\a))
               (many/p (==/p #\a) '((min . 1) (max . 4)))
               "aaaaa")
  (test-parses "with separator"
               ('(#\a #\space #\a #\space #\a #\space #\a))
               (many/p (==/p #\a) `((sep/p . ,(==/p #\space))))
               "a a a abcd")
  (test-parses "with separator, returns zero"
               ('(#\a #\a #\a #\a))
               (many/p (==/p #\a) `((sep/p . ,(discard/p (==/p #\space)))))
               "a a a abcd")
  (test-not-parses "with separator, fails at separator"
                   (many/p (==/p #\a)
                           `((sep/p . ,(discard/p (==/p #\space)))))
                   "a a a b")
  (test-parses "with separator, return at separator"
               ('(#\a #\a #\a))
               (handle-errors/p
                   (many/p (==/p #\a)
                           `((sep/p . ,(discard/p (==/p #\space)))
                             (expected-after-sep-error . e)))
                 ('e (lambda (k dto dict dyn mark i min max acc loop ignored)
                       (k (lambda () (values dict (reverse acc)))))))
               "a a a b")
  (test-parses "with separator, reinvoke at separator"
               ('(#\a #\a #\a #\a #\a))
               (handle-errors/p
                   (many/p (==/p #\a)
                           `((sep/p . ,(discard/p (==/p #\space)))
                             (expected-after-sep-error . e)))
                 ('e (lambda (k dto dict dyn mark i min max acc loop ignored)
                       (k (lambda ()
                            ((and/p (many/p (and/p (not/p (one-of/p '(#\space #\a)))
                                                   (discard/p advance/p)))
                                    (loop acc i))
                             dto dict dyn))))))
               "a a a b a a b"))

(define (test-many-until/p)
  (test-parses "simple without separator"
               ('(#\1 #\2 #\3 #\4))
               (many-until/p (satisfy/p char-numeric?)
                             (==/p #\.))
               "1234.")
  (test-parses "empty"
               ('())
               (many-until/p (satisfy/p char-numeric?)
                             (==/p #\.))
               ".")
  (test-parses "expected-sep-or-end-error"
               ('error 4 0 #f '(#\4 #\3 #\2 #\1) '<procedure>)
               (many-until/p (satisfy/p char-numeric?)
                             (==/p #\.)
                             '((expected-sep-or-end-error . error)))
               "1234,")
  (test-parses "recover after expected-sep-or-end-error, hits end"
               ('(#\1 #\2 #\3 #\4 #\5))
               (handle-errors/p
                   (many-until/p (satisfy/p char-numeric?)
                                 (==/p #\.)
                                 '((expected-sep-or-end-error . error)))
                 ('error (lambda (k dto dict dyn mark i min max acc loop)
                           (if (dict-ref dto dict 'eof?)
                               (values dict (reverse acc))
                               (k (lambda ()
                                    ((and/p (many/p (and/p
                                                     (not/p (or/p (==/p #\.)
                                                                  (satisfy/p
                                                                   char-numeric?)))
                                                     (discard/p advance/p)))
                                            (loop acc i))
                                     dto dict dyn)))))))
               "1234,,,,5.")
  (test-parses "recover after expected-sep-or-end-error, hits EOF"
               ('(#\1 #\2 #\3 #\4 #\5))
               (handle-errors/p
                   (many-until/p (satisfy/p char-numeric?)
                                 (==/p #\.)
                                 '((expected-sep-or-end-error . error)))
                 ('error (lambda (k dto dict dyn mark i min max acc loop)
                           (if (dict-ref dto dict 'eof?)
                               (values dict (reverse acc))
                               (k (lambda ()
                                    ((and/p (many/p (and/p
                                                     (not/p (or/p (==/p #\.)
                                                                  (satisfy/p
                                                                   char-numeric?)))
                                                     (discard/p advance/p)))
                                            (loop acc i))
                                     dto dict dyn)))))))
               "1234,,,,5")
  (test-parses "return after expected-sep-or-end-error"
               ('(#\1 #\2 #\3 #\4))
               (handle-errors/p
                   (many-until/p (satisfy/p char-numeric?)
                                 (==/p #\.)
                                 '((expected-sep-or-end-error . error)))
                 ('error (lambda (k dto dict dyn mark i min max acc loop)
                           (k (lambda () (values dict (reverse acc)))))))
               "1234,,,,5")
  (test-parses "too-little-error"
               ('error 3 4 #f '(#\3 #\2 #\1) '<procedure>)
               (many-until/p (satisfy/p char-numeric?)
                             (==/p #\.)
                             '((too-little-error . error)
                               (min . 4)))
               "123.")
  (test-parses "return after too-little-error"
               ('(#\1 #\2 #\3))
               (handle-errors/p
                   (many-until/p (satisfy/p char-numeric?)
                                 (==/p #\.)
                                 '((too-little-error . error)
                                   (min . 4)))
                 ('error (lambda (k dto dict dyn mark i min max acc loop)
                           (k (lambda () (values dict (reverse acc)))))))
               "123.")
  (test-parses "below maximum"
               ('(#\1 #\2))
               (many-until/p (satisfy/p char-numeric?)
                             (==/p #\.)
                             '((expected-end-error . error)
                               (max . 3)))
               "12.")
  (test-parses "at maximum"
               ('(#\1 #\2 #\3))
               (many-until/p (satisfy/p char-numeric?)
                             (==/p #\.)
                             '((expected-end-error . error)
                               (max . 3)))
               "123.")
  (test-not-parses "fails beyond maximum"
                   (many-until/p (satisfy/p char-numeric?)
                                 (==/p #\.)
                                 '((max . 3)))
                   "1234.")
  (test-parses "expected-end-error"
               ('e 3 0 3 '(#\1 #\2 #\3))
               (many-until/p (satisfy/p char-numeric?)
                             (==/p #\.)
                             '((expected-end-error . e)
                               (max . 3)))
               "1234.")
  (test-parses "returns after expected-end-error"
               ('(#\1 #\2 #\3))
               (handle-errors/p
                   (many-until/p (satisfy/p char-numeric?)
                                 (==/p #\.)
                                 '((expected-end-error . e)
                                   (max . 3)))
                 ('e (lambda (k dto dict dyn mark i min max acc)
                       (k (lambda () (values dict acc))))))
               "1234.")
  (test-parses "with separator"
               ('(#\1 #\, #\2 #\, #\3))
               (many-until/p (satisfy/p char-numeric?)
                             (==/p #\.)
                             `((sep/p . ,(==/p #\,))))
               "1,2,3.")
  (test-not-parses "fails if parses separator without value"
                   (many-until/p (satisfy/p char-numeric?)
                                 (==/p #\.)
                                 `((sep/p . ,(==/p #\,))))
                   "1,2,.")
  (test-parses "expected-after-sep-error"
               ('e 2 0 #f '(#\2 #\, #\1) '<procedure> '(#\,))
               (many-until/p (satisfy/p char-numeric?)
                             (==/p #\.)
                             `((sep/p . ,(==/p #\,))
                               (expected-after-sep-error . e)))
               "1,2,.")
  (test-parses "expected-after-sep-error, return"
               ('(#\1 #\2))
               (handle-errors/p
                   (many-until/p (satisfy/p char-numeric?)
                                 (==/p #\.)
                                 `((sep/p . ,(discard/p (==/p #\,)))
                                   (expected-after-sep-error . e)))
                 ('e (lambda (k dto dict dyn mark i min max acc loop ignored)
                       (k (lambda () (values dict (reverse acc)))))))
               "1,2,.")
  (test-parses "expected-after-sep-error, recover"
               ('(#\1 #\2 #\3))
               (handle-errors/p
                   (many-until/p (satisfy/p char-numeric?)
                                 (==/p #\.)
                                 `((sep/p . ,(discard/p (==/p #\,)))
                                   (expected-after-sep-error . e)))
                 ('e (lambda (k dto dict dyn mark i min max acc loop ignored)
                       (k (lambda ()
                            ((and/p (many/p (and/p (not/p (satisfy/p char-numeric?))
                                                   (discard/p advance/p)))
                                    (cond/p
                                     (eof/p (return/p (reverse acc)))
                                     (else (and/p (inject/p #\,)
                                                  (loop acc i)))))
                             dto dict dyn))))))
               "1,2,blahblah,3."))

(define (test-inject/p)
  (test-parses "inject into the input stream"
               ()
               (and/p (inject/p #\a)
                      (==seq/p "ab"))
               "b"))

(define (test-handlers)
  (test-group "simple error"
    (let ((k #f)
          (dto #f)
          (dict #f)
          (mark #f)
          (arg1 #f)
          (arg2 #f)
          (arg3 #f))
      (test-assert "parses"
                   (call/cc
                    (lambda (return)
                      (parse (phosphate-dto)
                             (char-sequence->dict "simple error" "")
                             (phosphate-empty-dict)
                             (error/p 'my-error 1 2 3)
                        ('my-error (lambda (%k %dto %dict dyn %mark %arg1 %arg2 %arg3)
                                     (set! k %k)
                                     (set! dto %dto)
                                     (set! dict %dict)
                                     (set! mark %mark)
                                     (set! arg1 %arg1)
                                     (set! arg2 %arg2)
                                     (set! arg3 %arg3)
                                     (return #t))))
                      #f)))
      (test-assert "continuation" (procedure? k))
      (test-assert "dto" (dto? dto))
      (test-assert "dict" (dictionary? dto dict))
      (test-eq "mark" 'my-error mark)
      (test-eqv "arg1" 1 arg1)
      (test-eqv "arg2" 2 arg2)
      (test-eqv "arg3" 3 arg3)))
  (test-parses "recovering from a parse error"
               ('(#\1 #\2 #\3 #\4))
               (handle-errors/p (many/p (satisfy/p char-numeric?)
                                        `((min . 4)
                                          (max . 4)
                                          (sep/p . ,(as-error/p 'seperator-missing
                                                                (discard/p (==/p #\.))))))
                 ('seperator-missing (lambda (k dto dict subdyn mark)
                                       (k (lambda ()
                                            ((and/p (many/p (!==/p #\.))
                                                    (or/p advance/p eof/p)
                                                    (return/p))
                                             dto dict subdyn))))))
               "11.2.3abcd.4"))

(define (test-parameters)
  (test-equal "parameterization for nesting levels"
              3
              (let-values (((dict val)
                            (parse (phosphate-dto)
                                   (char-sequence->dict "parameterization"
                                                        "((()")
                                   (dict-set! (phosphate-dto)
                                              (phosphate-empty-dict)
                                              'nesting-level
                                              0)
                                   (letrec ((p
                                             (lambda (dto dict dyn)
                                               ((or/p
                                                 (and/p (==seq/p "(")
                                                        (parameterize-update/p 'nesting-level
                                                                               (lambda (x)
                                                                                 (+ x 1))
                                                                               p))
                                                 (and/p (==seq/p ")")
                                                        (lv/p (((p)
                                                                (ref-parameter/p 'nesting-level)))
                                                          (return/p p))))
                                                dto dict dyn))))
                                     p))))
                val)))

