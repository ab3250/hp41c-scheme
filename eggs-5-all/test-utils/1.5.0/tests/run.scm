;;;;

(import test)

#; ;FIXME
(import (chicken format) (test-utils gloss format) (test-utils gloss basic))
(import (chicken format) (test-utils gloss))

(import (chicken pathname))
(import (test-utils run))
(import (test-utils test))

;Must set 1st thing
(runid 'EGG-NAME "test-utils")

;NOTE order
(define *tests* '("./test-utils-test.scm" "./three-test.scm" "./two-test.scm"))

(test-group "run-ident"
  (test-error "not alist is error" (run-ident 23))
  (test-error "bad alist is ferror" (run-ident '((23 . #f) "doesn't matter")))

  (test-group "does update"
    (let ((new '((a . #f) (b . #t) (c . 23)))
          (old (run-ident)) )
      (test-assert "cur is new" (list? (run-ident new)))
      (test "new is cur" new (run-ident))
      (test-assert "cur is old" (list? (run-ident old))) )
  )
)

(test-group "test-order<?"
  (define +tst+ (reverse *tests*))
  (define +len+ (length +tst+))
  (define +mid+ (floor (/ +len+ 2)))
  (define t<? (test-list-order< +tst+))

  ;same as (test-assert (<= 3 +len+))
  (test-assert (< 0 +mid+ (sub1 +len+)))

  (test-assert (t<? (list-ref +tst+ 0) (list-ref +tst+ (sub1 +len+))))
  (test-assert (not (t<? (list-ref +tst+ (sub1 +len+)) (list-ref +tst+ 0))))
  (test-assert (t<? (list-ref +tst+ 0) (list-ref +tst+ +mid+)))
  (test-assert (not (t<? (list-ref +tst+ +mid+) (list-ref +tst+ 0))))
  (test-assert (t<? (list-ref +tst+ +mid+) (list-ref +tst+ (sub1 +len+))))
  (test-assert (not (t<? (list-ref +tst+ (sub1 +len+)) (list-ref +tst+ +mid+))))
)

(test-group "runner"
  (test "test-utils" (runid 'EGG-NAME))
  (test "default dir" "." (runid 'test-directory))
  (test "default ext" "scm" (runid 'test-extension))

  (glossf "run-ident: ~S" (run-ident))
  (test-group "level 1"
    (define (empty-before id)
      (test (string-append "empty " (symbol->string id)) '() (runid id)))

    (gloss "level 1 (before 1st test)")
    (test-group "check using deprecated names"
      (for-each empty-before
                '(*csi-options*
                  *csi-excl-options*
                  *csc-options*
                  *csc-excl-options*
                  *test-excl-names*))
    )
    (gloss "level 1 (after 1st test)")

    (test "lexo test order" string<? (runid 'test-order))
    (test-group "level 2"
      (gloss "level 2 (before 1st test)")
      (test "expected test-lineup" *tests* (test-lineup))
      (gloss "level 2 (after 1st test)")
    )
  )
)

(test-group "test order"
  (define (myord a b)
    (test-assert "expected order arguments"
      (and (not (pathname-directory a))
           (equal? (pathname-directory a) (pathname-directory b))
           (not (pathname-extension a))
           (equal? (pathname-extension a) (pathname-extension b))))
      (string<? a b) )
  (test-assert "successful reset" (not (test-lineup #f)))
  (test "change order" myord (runid 'test-order myord))
  (test "changed order" myord (runid 'test-order))
  (let ((res (test-lineup)))
    (test "expected test-lineup" *tests* res) )
  (test "reset order" string<? (runid 'test-order string<?))
)

;FIXME w/ expected failure test(s)
(test-group "syntax for test list-of values"
  (define lks '(a b c))
  (define lvi '(1 2 3))
  (define lvf1 '(1.12345678 2.12345678 3.12345678))
  (define lvf2 '(1.12345999 2.12345999 3.12345999))

  (test-group "test-assert-each"
    (test-assert-each "1-arg" (a) (symbol? a) lks)
    (test-assert-each "2-arg" (a b) (and (symbol? a) (integer? b)) lks lvi)
  )

  (test-group "test-each"
    (test-each "floats match" lvf2 (a) a lvf1)
    (test-each "syms match" lks (a) a lks)
  )
)

(test-group "syntax for test times"
  (test-assert-times "(symbol? 'a)" 5 (symbol? 'a))
  (test-assert-times "(not (symbol? \"a\"))" 5 (not (symbol? "a")))
  (test-times "(* 1 2)" 5 (+ 1 1) (* 1 2))
)

;quit when not ahead
(when (positive? (test-failure-count)) (test-exit))

;otherwise continue w/ testing
(gloss "Hello 1, 3 & 2")
(run-tests)
