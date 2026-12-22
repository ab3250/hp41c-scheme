(define-syntax test-parser
  (syntax-rules ()
    ((_ name output parser input)
     (test-equal name
                 output
                 (let ((h (lambda (k dto dict dyn . rest)
                            (apply values dict rest))))
                   (let-values (((dict . rest)
                                 (parse (phosphate-dto)
                                        (char-sequence->dict name input)
                                        (phosphate-empty-dict)
                                   parser
                                   (#t h))))
                     (test-result-set! (test-runner-current)
                                       'dict dict)
                     (map (lambda (x)
                            (if (procedure? x)
                                '<procedure>
                                x))
                          rest)))))))

(define (test-whitespace)
  (test-parser "no whitespace"
               '()
               whitespace/p
               "")
  (test-parser "some whitespace"
               '()
               whitespace/p
               "    \n\t    \r"))

(define (test-atoms)
  (test-parser "true" '(#t) true/p "true")
  (test-parser "false" '(#f) false/p "false")
  (test-parser "null" '(null) null/p "null"))

(define-syntax test-parser/eps
  (syntax-rules ()
    ((_ name output eps parser input)
     (test-approximate name
                       output
                       (let-values (((dict val)
                                     (parse (phosphate-dto)
                                            (char-sequence->dict name input)
                                            (phosphate-empty-dict)
                                       parser
                                       (#f (lambda (k dto dict . rest)
                                             (values dict +nan.0))))))
                         (test-result-set! (test-runner-current)
                                           'dict dict)
                         val)
                       eps))))

(define (test-numbers)
  (test-parser "0" '(0) (number/p) "0")
  (test-parser "1" '(1) (number/p) "1")
  (test-parser "-1" '(-1) (number/p) "-1")
  (test-parser "10" '(10) (number/p) "10")
  (test-parser "-10" '(-10) (number/p) "-10")
  (test-parser/eps "0.1" 0.1 0.001 (number/p) "0.1")
  (test-parser/eps "0.01" 0.01 0.0001 (number/p) "0.01")
  (test-parser/eps "-0.1" -0.1 0.001 (number/p) "-0.1")
  (test-parser/eps "-0.01" -0.01 0.0001 (number/p) "-0.01")
  (test-parser/eps "99.91" 99.91 0.0001 (number/p) "99.91")
  (test-parser/eps "-99.91" -99.91 0.0001 (number/p) "-99.91")
  (test-parser/eps "1e0" 1.0 0.1 (number/p) "1e0")
  (test-parser/eps "1e+0" 1.0 0.1 (number/p) "1e+0")
  (test-parser/eps "1e-0" 1.0 0.1 (number/p) "1e-0")
  (test-parser/eps "5e10" 5e10 0.1 (number/p) "5e10")
  (test-parser/eps "5e+10" 5e10 0.1 (number/p) "5e+10")
  (test-parser/eps "5e-10" 5e-10 1e-11 (number/p) "5e-10")
  (test-parser/eps "5e10" 5e10 0.1 (number/p) "5e10")
  (test-parser/eps "5E+10" 5e10 0.1 (number/p) "5E+10")
  (test-parser/eps "5E-10" 5e-10 1e-11 (number/p) "5E-10")
  (test-parser/eps "-5e10" -5e10 0.1 (number/p) "-5e10")
  (test-parser/eps "-5e+10" -5e10 0.1 (number/p) "-5e+10")
  (test-parser/eps "-5e-10" -5e-10 1e-11 (number/p) "-5e-10")
  (test-parser/eps "5.5e5" 5.5e5 1 (number/p) "5.5e5")
  (test-parser "no-digits-after-frac"
               '(no-digits-after-frac 0 1 #f () <procedure>)
               (number/p)
               "1.")
  (test-parser "no-digits-after-e, no sign"
               '(no-digits-after-e 0 1 #f () <procedure>)
               (number/p)
               "1e")
  (test-parser "no-digits-after-e, +"
               '(no-digits-after-e 0 1 #f () <procedure>)
               (number/p)
               "1e+")
  (test-parser "no-digits-after-e, -"
               '(no-digits-after-e 0 1 #f () <procedure>)
               (number/p)
               "1e-"))

(define (test-string)
  (test-parser "one char"
               '("a")
               (string/p)
               "\"a\"")
  (test-parser "two chars"
               '("ab")
               (string/p)
               "\"ab\"")
  (test-parser "one escape"
               '("\n")
               (string/p)
               "\"\\n\"")
  (test-parser "multiple escapes"
               `(,(string #\newline
                          #\tab
                          #\return
                          #\x0C
                          #\\
                          #\/))
               (string/p)
               "\"\\n\\t\\r\\f\\\\\\/\"")
  (test-parser "Proper unicode escape"
               `(,(string #\x01))
               (string/p)
               "\"\\u0001\"")
  (test-parser "Surrogate pair, uppercase chars"
               `(,(string #\x1FBC5))
               (string/p)
               "\"\\uD83E\\uDFC5\"")
  (test-parser "Surrogate pair, lowercase chars"
               `(,(string #\x1FBC5))
               (string/p)
               "\"\\ud83e\\udfc5\"")
  (test-parser "Lone surrogate"
               '(lone-surrogate #xD801)
               (string/p)
               "\"\\ud801\"")
  (test-parser "Lone low surrogate"
               '(lone-surrogate #xDC37)
               (string/p)
               "\"\\udc37\"")
  (test-parser "Two high surrogates"
               '(lone-surrogate #xD801)
               (string/p)
               "\"\\uD801\\uD801\"")
  (test-parser "Two low surrogates"
               '(lone-surrogate #xDC37)
               (string/p)
               "\"\\udc37\\udc37\"")
  (test-parser "handle lone escape"
               `(,(string #\xFFFD #\A))
               (handle-errors/p (string/p)
                 ('lone-surrogate (lambda (k dto dict . rest)
                                    (k (lambda ()
                                         (values dict #\xFFFD))))))
               "\"\\udc37A\"")
  (test-parser "handle multiple lone escapes"
               `(,(string #\xFFFD #\xFFFD))
               (handle-errors/p (string/p)
                 ('lone-surrogate (lambda (k dto dict . rest)
                                    (k (lambda ()
                                         (values dict #\xFFFD))))))
               "\"\\udc37\\udc37\"")
  (test-parser "truncated escape"
               '(invalid-unicode-escape)
               (string/p)
               "\"\\u1\"")
  (test-parser "Handling a truncated escape"
               `(,(string #\xFFFD #\G))
               (handle-errors/p (string/p)
                 ('invalid-unicode-escape (lambda (k dto dict . rest)
                                            (k (lambda ()
                                                 (values dict #xFFFD))))))
               "\"\\u1G\"")
  (test-parser "unknown escape"
               '(unknown-escape)
               (string/p)
               "\"\\e\"")
  (test-parser "expected-end-of-string at EOF"
               '(expected-end-of-string ())
               (string/p)
               "\"")
  (test-parser "expected-end-of-string, newline inside"
               '(expected-end-of-string (#\a))
               (string/p)
               "\"a\nb\""))

(define (test-object)
  (test-parser "empty object"
               '(())
               (object/p fail/p fail/p)
               "{}")
  (test-parser "empty object with whitepsace inside"
               '(())
               (object/p fail/p fail/p)
               "{  \r\n   }")
  (test-parser "object with a single key"
               '((("a" . "a")))
               (object/p (string/p) (string/p))
               "{\"a\":\"a\"}")
  (test-parser "object with a single key and whitespace"
               '((("a" . "a")))
               (object/p (string/p) (string/p))
               "{   \"a\"   :   \"a\"     }")
  (test-parser "object with two keys"
               '((("a" . "a") ("b" . "b")))
               (object/p (string/p) (string/p))
               "{\"a\":\"a\",\"b\":\"b\"}")
  (test-parser "object with two keys, same key"
               '((("a" . "a") ("a" . "b")))
               (object/p (string/p) (string/p))
               "{\"a\":\"a\",\"a\":\"b\"}")
  (test-parser "missing key separator"
               '(expected-key-separator)
               (object/p (string/p) (string/p))
               "{\"a\" \"b\"}")
  (test-parser "missing value"
               '(expected-value "a")
               (object/p (string/p) (string/p))
               "{\"a\" : }")
  (test-parser "missing separator between pairs"
               '(expected-comma-or-end-of-object 1 0 #f (("a" . "a")) <procedure>)
               (object/p (string/p) (string/p))
               "{\"a\" : \"a\" \"b\":\"b\" }")
  (test-parser "dangling separator"
               '(expected-value-after-sep-in-object 1 0 #f (("a" . "a")) <procedure> ())
               (object/p (string/p) (string/p))
               "{\"a\":\"a\",}")
  (test-parser "object with minimum, passes"
               '((("a" . "a")))
               (object/p (string/p) (string/p) 1)
               "{\"a\":\"a\"}")
  (test-parser "object with minimum, fails"
               '(object-too-small 0 1 #f () <procedure>)
               (object/p (string/p) (string/p) 1)
               "{}")
  (test-parser "object with maximum, succeeds at limit"
               '((("a" . "a") ("b" . "b")))
               (object/p (string/p) (string/p) 0 2)
               "{\"a\":\"a\",\"b\":\"b\"}")
  (test-parser "object with maximum, between"
               '((("a" . "a")))
               (object/p (string/p) (string/p) 0 2)
               "{\"a\":\"a\"}")
  (test-parser "object with maximum, above limit"
               '(expected-end-of-object 2 0 2
                                        (("a" . "a")
                                         ("b" . "b")))
               (object/p (string/p) (string/p) 0 2)
               "{\"a\":\"a\",\"b\":\"b\",\"c\":\"c\"}")
  (test-parser "object with minimum and maximum, between"
               '((("a" . "a")))
               (object/p (string/p) (string/p) 1 2)
               "{\"a\":\"a\"}")
  (test-parser "object*/p with zero entries, successful"
               '(())
               (object*/p (string/p))
               "{}")
  (test-parser "object*/p with zero entries, failure"
               '(expected-end-of-object ())
               (object*/p (string/p))
               "{\"a\":\"a\"}")
  (test-parser "object*/p with one entry, successful"
               '((("a" . "a")))
               (object*/p (string/p)
                          "a" (as-string/p "a"))
               "{\"a\":\"a\"}")
  (test-parser "object*/p with one entry, fails because of key"
               '(unexpected-key "b" ())
               (object*/p (string/p)
                          "a" (as-string/p "a"))
               "{\"b\":\"a\"}")
  (test-parser "object*/p with one entry, fails because of value"
               '(unexpected-value "a")
               (object*/p (string/p) "a" (as-string/p "a"))
               "{\"a\":\"b\"}")
  (test-parser "object*/p with one entry, fails because of multiple entries"
               '(expected-end-of-object (("a" . "a")))
               (object*/p (string/p) "a" (as-string/p "a"))
               "{\"a\":\"a\", \"b\":\"b\"}")
  (test-parser "object*/p with two entries, in order"
               '((("a" . "a") ("b" . "b")))
               (object*/p (string/p)
                          "a" (as-string/p "a")
                          "b" (as-string/p "b"))
               "{\"a\":\"a\",\"b\":\"b\"}")
  (test-parser "object*/p with two entries, out of order"
               '((("b" . "b") ("a" . "a")))
               (object*/p (string/p)
                          "a" (as-string/p "a")
                          "b" (as-string/p "b"))
               "{\"b\":\"b\",\"a\":\"a\"}")
  (test-parser "object*/p with two entries, second keys fails"
               '(unexpected-key "c" (("a" . "a")))
               (object*/p (string/p)
                          "a" (as-string/p "a")
                          "b" (as-string/p "b"))
               "{\"a\":\"a\",\"c\":\"c\"}")
  (test-parser "object*/p with two entries, second value fails"
               '(unexpected-value "b")
               (object*/p (string/p)
                          "a" (as-string/p "a")
                          "b" (as-string/p "b"))
               "{\"a\":\"a\",\"b\":\"c\"}"))

(define (test-array)
  (test-parser "empty array"
               '(#())
               (array/p fail/p)
               "[]")
  (test-parser "empty array with whitespace"
               '(#())
               (array/p fail/p)
               "[     \n   ]")
  (test-parser "empty array without end of array"
               '(expected-comma-or-end-of-array 0 0 #f () <procedure>)
               (array/p fail/p)
               "[      ")
  (test-parser "array with one element"
               '(#("a"))
               (array/p (string/p))
               "[\"a\"]")
  (test-parser "array with two elements"
               '(#("a" "b"))
               (array/p (string/p))
               "[\"a\", \"b\"]")
  (test-parser "array with one element, without end of array"
               '(expected-comma-or-end-of-array 1 0 #f ("a") <procedure>)
               (array/p (string/p))
               "[\"a\"")
  (test-parser "array with dangling comma"
               '(expected-value-after-sep-in-array 1 0 #f ("a") <procedure> ())
               (array/p (string/p))
               "[\"a\" , ]")
  (test-parser "array without separator"
               '(expected-comma-or-end-of-array 1 0 #f ("a") <procedure>)
               (array/p (string/p))
               "[\"a\" \"b\"]")
  (test-parser "array with minimum, at limit"
               '(#(#t))
               (array/p true/p 1)
               "[true]")
  (test-parser "array with minimum, beyond limit"
               '(#(#t #t))
               (array/p true/p 1)
               "[true, true]")
  (test-parser "array with minimum, below limit"
               '(array-too-small 0 1 #f () <procedure>)
               (array/p true/p 1)
               "[]")
  (test-parser "array with maximum, at limit"
               '(#(#t #t))
               (array/p true/p 0 2)
               "[true, true]")
  (test-parser "array with maximum, empty"
               '(#())
               (array/p true/p 0 2)
               "[]")
  (test-parser "array with maximum, beyond"
               '(expected-end-of-array 2 0 2 (#t #t))
               (array/p true/p 0 2)
               "[true, true, true]")
  (test-parser "empty array*"
               '(#())
               (array*/p)
               "[]")
  (test-parser "empty array* fails"
               '(expected-end-of-array #())
               (array*/p)
               "[\"a\"]")
  (test-parser "array* of one element, successful"
               '(#(null))
               (array*/p null/p)
               "[ null ]")
  (test-parser "array* of one element, fails on empty"
               '(unexpected-array-value)
               (array*/p null/p)
               "[]")
  (test-parser "array* of one element, fails on mismatch"
               '(unexpected-array-value)
               (array*/p null/p)
               "[\"null\"]")
  (test-parser "array* of two elements, successful"
               '(#(#t #f))
               (array*/p true/p false/p)
               "[true, false]")
  (test-parser "array* of two elements, fails on permutation"
               '(unexpected-array-value)
               (array*/p true/p false/p)
               "[false, true]")
  (test-parser "array* of two elements, fails on too short"
               '(expected-array-separator 2 2 (#t))
               (array*/p true/p false/p)
               "[true]")
  (test-parser "array* of two elements, fails on too long"
               '(expected-end-of-array #(#t #f))
               (array*/p true/p false/p)
               "[true, false, true]"))

(define (test-RFC8259/p)
  (test-parser "example data"
               '((("url" . "https://example.com")
                  ("cached" . #f)
                  ("related" . null)
                  ("pages" . #("/index.html" "/login.html"))
                  ("metadata" . (("author" . null)))))
               RFC8259/p
               "{\"url\" : \"https://example.com\",
                 \"cached\" : false,
                 \"related\" : null,
                 \"pages\" : [\"/index.html\", \"/login.html\"],
                 \"metadata\" : {\"author\" : null}
                }"))

(define (test-RFC8259-JSON)
  (test-group "whitespace" (test-whitespace))
  (test-group "atoms" (test-atoms))
  (test-group "numbers" (test-numbers))
  (test-group "strings" (test-string))
  (test-group "objects" (test-object))
  (test-group "arrays" (test-array))
  (test-group "RFC8259/p" (test-RFC8259/p)))
