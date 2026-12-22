(define (test-simple-CSV)
  (define escaped-char/p
    (cond/p
     ((==/p #\") (==/p #\"))
     (else advance/p)))
  (define escaped/p
    (and/p (==/p #\")
           (lv/p (((lst)
                   (many-until/p escaped-char/p
                                 (and/p (==/p #\")
                                        (not/p (==/p #\"))))))
             (return/p (list->string lst)))))
  (define unescaped-char/p
    (satisfy/p (lambda (x)
                 (and (not (char<? x #\x20))
                      (not (char=? x #\x22))
                      (not (char=? x #\x2C))
                      (not (char=? x #\x7F))))))
  (define unescaped/p
    (lv/p (((lst) (many/p unescaped-char/p)))
      (return/p (list->string lst))))
  (define field/p
    (cond/p
     ((lookahead/p (==/p #\")) escaped/p)
     (else unescaped/p)))
  (define comma/p (discard/p (==/p #\,)))
  (define crlf/p
    (==seq/p "\r\n"))
  (define record/p
    (many-until/p field/p
                  (lookahead/p (or/p crlf/p eof/p))
                  `((sep/p . ,comma/p))))
  (define csv-eof/p
    (or/p eof/p (and/p crlf/p eof/p)))
  (define csv/p
    (many-until/p record/p
                  csv-eof/p
                  `((sep/p . ,crlf/p))))
  (define (parse-csv str)
    (parse (phosphate-dto)
           (char-sequence->dict "<stdin>" str)
           (phosphate-empty-dict)
      csv/p
      (#t (lambda (k dto dict dyn mark . rest)
            (values dict #f)))))
  (let-syntax ((test (syntax-rules ()
                       ((_ name expected input)
                        (let-values (((dict rest)
                                      (parse-csv input)))
                          (test-equal name expected rest))))))
    (test "empty" '() "")
    (test "single line"
          '(("a" "b" "c"))
          "a,b,c")
    (test "empty field"
          '(("a" "" "b"))
          "a,,b")
    (test "invalid text in field"
          #f
          "unescaped\ntext")
    (test "single line, terminated with CRLF"
          '(("a" "b" "c"))
          "a,b,c\r\n")
    (test "two lines"
          '(("a" "b" "c") ("d" "e" "f"))
          "a,b,c\r\nd,e,f")
    (test "two lines, terminated with CRLF"
          '(("a" "b" "c") ("d" "e" "f"))
          "a,b,c\r\nd,e,f\r\n")
    (test "three lines, one empty"
          '(("a" "b" "c") () ("d" "e" "f"))
          "a,b,c\r\n\r\nd,e,f")
    (test "single record"
          '(("ababababab"))
          "ababababab")
    (test "long text"
          '(("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
          "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa,bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
    (test "escaped field"
          '(("abcd\r\n\"efgh"))
          "\"abcd\r\n\"\"efgh\"")
    (test "EOF in escaped field"
          #f
          "\"abcd")
    (test "escaped fields"
          '(("this" "is" "\"escaped\"" "fields"))
          "\"this\",\"is\",\"\"\"escaped\"\"\",\"fields\"\r\n")
    (test "multiple records with escaped fields"
          '(("here is an\r\nescaped field" "in the first record")
            ("here is \"another\""))
          "\"here is an\r\nescaped field\",in the first record\r\n\"here is \"\"another\"\"\"")))

(define (test-simple-CSV-with-errors)
  (define comma/p
    (discard/p (==/p #\,)))
  (define crlf/p
    (==seq/p "\r\n"))
  (define escaped-char/p
    (cond/p
     ((==/p #\") (==/p #\"))
     (else advance/p)))
  (define escaped/p
    (and/p (==/p #\")
           (lv/p (((lst)
                   (many-until/p escaped-char/p
                                 (and/p (==/p #\")
                                        (not/p (==/p #\")))
                                 '((expected-sep-or-end-error
                                    . EOF-in-escaped-text)))))
             (let ((str (if (list? lst) (list->string lst) lst)))
               (cond/p
                ((or/p eof/p
                       (lookahead/p comma/p)
                       (lookahead/p crlf/p))
                 (return/p str))
                (else (error/p 'garbage-after-escaped str)))))))
  (define unescaped-char/p
    (satisfy/p (lambda (x)
                 (and (not (char<? x #\x20))
                      (not (char=? x #\x22))
                      (not (char=? x #\x2C))
                      (not (char=? x #\x7F))))))
  (define unescaped/p
    (lv/p (((lst) (many/p unescaped-char/p)))
      (let ((str (if (list? lst) (list->string lst) lst)))
        (cond/p
         ((or/p eof/p (lookahead/p comma/p) (lookahead/p crlf/p))
          (return/p str))
         (else (error/p 'garbage-after-unescaped str))))))
  (define field/p
    (cond/p
     ((lookahead/p (==/p #\")) escaped/p)
     (else unescaped/p)))
  (define record/p
    (handle-errors/p
        (many-until/p field/p
                      (lookahead/p (or/p crlf/p eof/p))
                      `((sep/p . ,comma/p)))
      ('return-from-record (lambda (k dto dict dyn mark value)
                             (values dict value)))))
  (define csv-eof/p
    (or/p eof/p (and/p crlf/p eof/p)))
  (define csv/p
    (many-until/p record/p
                  csv-eof/p
                  `((sep/p . ,crlf/p))))
  (define abort-after-field/p
    (skip/p (and/p (not/p (or/p comma/p crlf/p eof/p))
                   advance/p)))
  (define abort-field/p
    (cond/p
     ((==/p #\") (and/p (skip/p (cond/p
                                 ((==/p #\") (==/p #\"))
                                 (else advance/p)))
                        (or/p (==/p #\") (return/p))
                        abort-after-field/p))
     (else abort-after-field/p)))
  (define abort-record/p
    (many-until/p abort-field/p
                  (lookahead/p (or/p eof/p crlf/p))
                  `((sep/p . ,comma/p))))
  (define (parse-csv str)
    (parse (phosphate-dto)
           (char-sequence->dict "<stdin>" str)
           (phosphate-empty-dict)
      csv/p
      ('garbage-after-escaped
       (lambda (k dto dict dyn mark str)
         (k (lambda ()
              ((and/p abort-after-field/p
                      (return/p str))
               dto dict dyn)))))
      ('garbage-after-unescaped
       (lambda (k dto dict dyn mark str)
         (k (lambda ()
              ((and/p abort-after-field/p
                      abort-record/p
                      (error/p 'return-from-record #f))
               dto dict dyn)))))
      ('EOF-in-escaped-text
       (lambda (k dto dict dyn mark . rest)
         (k (lambda ()
              (values dict #f)))))))
  (let-syntax ((test
                (syntax-rules ()
                  ((_ name expected input)
                   (test-equal name
                               expected
                               (let-values (((dict value)
                                             (parse-csv input)))
                                 value))))))
    (test "empty" '() "")
    (test "single line"
          '(("a" "b" "c"))
          "a,b,c")
    (test "empty field"
          '(("a" "" "b"))
          "a,,b")
    (test "single line, terminated with CRLF"
          '(("a" "b" "c"))
          "a,b,c\r\n")
    (test "two lines"
          '(("a" "b" "c") ("d" "e" "f"))
          "a,b,c\r\nd,e,f")
    (test "two lines, terminated with CRLF"
          '(("a" "b" "c") ("d" "e" "f"))
          "a,b,c\r\nd,e,f\r\n")
    (test "three lines, one empty"
          '(("a" "b" "c") () ("d" "e" "f"))
          "a,b,c\r\n\r\nd,e,f")
    (test "single record"
          '(("ababababab"))
          "ababababab")
    (test "long text"
          '(("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
          "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa,bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
    (test "escaped field"
          '(("abcd\r\n\"efgh"))
          "\"abcd\r\n\"\"efgh\"")
    (test "escaped fields"
          '(("this" "is" "\"escaped\"" "fields"))
          "\"this\",\"is\",\"\"\"escaped\"\"\",\"fields\"\r\n")
    (test "multiple records with escaped fields"
          '(("here is an\r\nescaped field" "in the first record")
            ("here is \"another\""))
          "\"here is an\r\nescaped field\",in the first record\r\n\"here is \"\"another\"\"\"")
    (test "garbage after escaped"
          '(("field" "my \"escaped\" field" "next field")
            ("other" "field"))
          "field,\"my \"\"escaped\"\" field\" with \"garbage,next field\r\nother,field\r\n")
    (test "garbage after unescaped"
          '(#f ("but" "this" "will") ("and" "this" "one"))
          "this,whole,field,will\nnot exist,\"even with \r\nescaping\"\r\nbut,this,will\r\nand,this,one")
    (test "multiple garbage"
          '(#f #f ("this" "is OK"))
          "multiple,garbage \n, and \"this has a \r\n in it, causing another row\", extra stuff\r\nthis,is OK")
    (test "EOF in escaped"
          '(("a" "record" "with" #f))
          "a,record,with,\"EOF")))

(define (test-simple-CSV-with-limits)
  (define comma/p
    (discard/p (==/p #\,)))
  (define crlf/p
    (==seq/p "\r\n"))
  (define escaped-char/p
    (cond/p
     ((==/p #\") (==/p #\"))
     (else advance/p)))
  (define escaped/p
    (and/p (==/p #\")
           (lv/p (((max) (ref-parameter/p 'field-max))
                  ((lst)
                   (many-until/p escaped-char/p
                                 (and/p (==/p #\")
                                        (not/p (==/p #\")))
                                 `((expected-sep-or-end-error
                                    . EOF-in-escaped-text)
                                   (max . ,max)
                                   (expected-end-error . escaped-too-big)))))
             (let ((str (if (list? lst) (list->string lst) lst)))
               (cond/p
                ((or/p eof/p
                       (lookahead/p comma/p)
                       (lookahead/p crlf/p))
                 (return/p str))
                (else (error/p 'garbage-after-escaped str)))))))
  (define unescaped-char/p
    (satisfy/p (lambda (x)
                 (and (not (char<? x #\x20))
                      (not (char=? x #\x22))
                      (not (char=? x #\x2C))
                      (not (char=? x #\x7F))))))
  (define unescaped/p
    (lv/p (((max) (ref-parameter/p 'field-max))
           ((lst) (many/p unescaped-char/p
                          `((max . ,max)))))
      (let ((str (if (list? lst) (list->string lst) lst)))
        (cond/p
         ((or/p eof/p (lookahead/p comma/p) (lookahead/p crlf/p))
          (return/p str))
         ((lookahead/p unescaped-char/p)
          (error/p 'unescaped-too-big))
         (else (error/p 'garbage-after-unescaped str))))))
  (define field/p
    (cond/p
     ((lookahead/p (==/p #\")) escaped/p)
     (else unescaped/p)))
  (define record/p
    (lv/p (((max) (ref-parameter/p 'record-max)))
      (handle-errors/p
          (many-until/p field/p
                        (lookahead/p (or/p crlf/p eof/p))
                        `((sep/p . ,comma/p)
                          (max . ,max)
                          (expected-end-error . record-too-big)))
        ('return-from-record (lambda (k dto dict dyn mark value)
                               (values dict value))))))
  (define csv-eof/p
    (or/p eof/p (and/p crlf/p eof/p)))
  (define csv/p
    (lv/p (((max) (ref-parameter/p 'file-max)))
      (many-until/p record/p
                    csv-eof/p
                    `((sep/p . ,crlf/p)
                      (max . ,max)
                      (expected-end-error . file-too-big)))))
  (define abort-after-field/p
    (skip/p (and/p (not/p (or/p comma/p crlf/p eof/p))
                   advance/p)))
  (define abort-field/p
    (cond/p
     ((==/p #\") (and/p (skip/p (cond/p
                                 ((==/p #\") (==/p #\"))
                                 (else advance/p)))
                        (or/p (==/p #\") (return/p))
                        abort-after-field/p))
     (else abort-after-field/p)))
  (define abort-record/p
    (many-until/p abort-field/p
                  (lookahead/p (or/p eof/p crlf/p))
                  `((sep/p . ,comma/p))))
  (define (parse-csv str file-max record-max field-max)
    (parse (phosphate-dto)
           (char-sequence->dict "<stdin>" str)
           (phosphate-empty-dict)
      (parameterize/p csv/p
                      'file-max file-max
                      'record-max record-max
                      'field-max field-max)
      ('garbage-after-escaped
       (lambda (k dto dict dyn mark str)
         (k (lambda ()
              ((and/p abort-after-field/p
                      (return/p str))
               dto dict dyn)))))
      ('garbage-after-unescaped
       (lambda (k dto dict dyn mark str)
         (k (lambda ()
              ((and/p abort-after-field/p
                      abort-record/p
                      (error/p 'return-from-record #f))
               dto dict dyn)))))
      ('EOF-in-escaped-text
       (lambda (k dto dict dyn mark . rest)
         (k (lambda ()
              (values dict #f)))))
      (#t (lambda (k dto dict dyn mark . rest)
            (values dict mark)))))
  (letrec-syntax ((test
                   (syntax-rules ()
                     ((_ name expected input)
                      (test name #f #f #f expected input))
                     ((_ name file-max record-max field-max expected input)
                      (test-equal name
                                  expected
                                  (let-values (((dict value)
                                                (parse-csv input file-max record-max field-max)))
                                    value))))))
    (test "empty" '() "")
    (test "single line"
          '(("a" "b" "c"))
          "a,b,c")
    (test "empty field"
          '(("a" "" "b"))
          "a,,b")
    (test "single line, terminated with CRLF"
          '(("a" "b" "c"))
          "a,b,c\r\n")
    (test "two lines"
          '(("a" "b" "c") ("d" "e" "f"))
          "a,b,c\r\nd,e,f")
    (test "two lines, terminated with CRLF"
          '(("a" "b" "c") ("d" "e" "f"))
          "a,b,c\r\nd,e,f\r\n")
    (test "three lines, one empty"
          '(("a" "b" "c") () ("d" "e" "f"))
          "a,b,c\r\n\r\nd,e,f")
    (test "single record"
          '(("ababababab"))
          "ababababab")
    (test "long text"
          '(("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))
          "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa,bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
    (test "escaped field"
          '(("abcd\r\n\"efgh"))
          "\"abcd\r\n\"\"efgh\"")
    (test "escaped fields"
          '(("this" "is" "\"escaped\"" "fields"))
          "\"this\",\"is\",\"\"\"escaped\"\"\",\"fields\"\r\n")
    (test "multiple records with escaped fields"
          '(("here is an\r\nescaped field" "in the first record")
            ("here is \"another\""))
          "\"here is an\r\nescaped field\",in the first record\r\n\"here is \"\"another\"\"\"")
    (test "garbage after escaped"
          '(("field" "my \"escaped\" field" "next field")
            ("other" "field"))
          "field,\"my \"\"escaped\"\" field\" with \"garbage,next field\r\nother,field\r\n")
    (test "garbage after unescaped"
          '(#f ("but" "this" "will") ("and" "this" "one"))
          "this,whole,field,will\nnot exist,\"even with \r\nescaping\"\r\nbut,this,will\r\nand,this,one")
    (test "multiple garbage"
          '(#f #f ("this" "is OK"))
          "multiple,garbage \n, and \"this has a \r\n in it, causing another row\", extra stuff\r\nthis,is OK")
    (test "EOF in escaped"
          '(("a" "record" "with" #f))
          "a,record,with,\"EOF")
    (test "field limit reached, unescaped"
          #f #f 4
          'unescaped-too-big
          "one,two,three")
    (test "field limit reached, escaped"
          #f #f 4
          'escaped-too-big
          "one,two,\"three\"")
    (test "field limit not reached due to escape sequences"
          #f #f 4
          '(("this" "is" "mine" "\"!\"" "only"))
          "this,is,mine,\"\"\"!\"\"\",only")
    (test "record limit reached"
          #f 4 #f
          'record-too-big
          "this,record,is,too,big")
    (test "file limit reached"
          2 #f #f
          'file-too-big
          "this,file\r\nis too\r\nbig")))
