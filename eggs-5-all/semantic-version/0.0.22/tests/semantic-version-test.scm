;;;; semantic-version-test.scm  -*- Scheme -*-
;;;; Kon Lovett, Apr '21

(import test)
(import (test-utils gloss) (only (chicken format) format))

(test-begin "Semantic Version")

;;;

(import semantic-version)
(import (chicken fixnum) (chicken port) (srfi 69))

(test "makes empty" (make-version 0) (version))
(test "extends empty" (string->version "1.b;ex")
                      (version-extend (version) 1 #\. "b" #\; "ex"))

(test-error (version 'a 2 #\c))
(test-assert (version? (version 'a 2 "c")))

(test (version 'a 2 "c") (version-copy (version 'a 2 "c")))

(test "record print" "#<version \"a.2.c\">"
                     (with-output-to-string (lambda () (display (version 'a 2 "c")))))

;assumes 1st is always "."
(test (version 'a 2 "c") (string->version "a.2.c"))

(test 3 (version-depth (version 'a 2 "c")))

(test-assert (version? (string->version "a.2,c")))
(test-assert (not (version? #t)))

(test "a.2,c" (version->string (string->version "a.2,c")))
(let ((ver "a.2,c"))
  (test '("a" 2 "c") (version-parts (string->version ver)))
  (test '(#\. #\,) (version-puncs (string->version ver))) )

(test '("a" #\. 2 #\, "c") (version->list (list->version '("a" #\. 2 #\, "c"))))

(test-assert (negative? (version-compare (version 1 2 3) (version 1 11 3))))
(test-assert (positive? (version-compare (version 1 11 3) (version 1 2 3))))
(test-assert (zero? (version-compare (version 1 2 3) (version 1 2 3))))

(test-assert (negative? (version-compare (version 1 2 3) (version 1 2 3 0) #t)))
(test-assert (zero? (version-compare (version 1 2 3) (version 1 2 3 0))))

(test (version "a" 1 "c" 1) (version-pred (version "a" 2 "c" 1) 1 1))
(test "default succ elm is last (w/o find)"
      (version "a" 2 "c" 0) (version-pred (version "a" 2 "c" 1)))

;actually "unavailable error"
(test-error "underflow error" (version-pred (version "a" 2 "c" 0)))
(test-error "overflow error" (version-succ (version "a" 2 "c" most-positive-fixnum)))
(test-error "index underflow" (version-succ (version "a" 2 "c") 1 -1))
(test-error "index overflow" (version-succ (version "a" 2 "c") 1 100))
(test-error "amount underflow" (version-succ (version "a" 2 "c") -1 0))

(test "default succ elm is last (w/o find)"
      (version 1 2 4) (version-succ (version 1 2 3)))
(test "default succ elm is last (w/ find)"
      (string->version "python:3.10-slim-bullseye")
      (version-succ (string->version "python:3.9-slim-bullseye") 1 #f #t))
(test-error "default succ elm is last (w/o find)"
            (version-succ (string->version "python:3.9-slim-bullseye")))
(test (string->version "python:3.10-slim-bullseye")
      (version-succ (string->version "python:3.9-slim-bullseye") 1 2))

(let ((ver (version 'a 1 'b 2 "extra")))
  (test "idx should be nth" (version 'a 0 'b 2 "extra") (version-pred! ver 1 1))
  (test-assert "!'ed" (version=? (version 'a 0 'b 2 "extra") ver)) )

(test (string->version "a.2.c,27-X") (version-extend (version 'a 2 "c") #\, 27 #\- 'X))

(test (version 'a 2 "c" 0 0) (version-depth+ (version 'a 2 "c") 2 0))
(test (version 'a) (version-depth- (version 'a 2 "c") 2))

;;

#|
(import (srfi 128))

(define (version-comparator)
  (make-comparator version? version=? version<? version-hash) )

(let ((cmptr (version-comparator)))
  (test-assert (comparator-test-type cmptr (version "a" 2 "c")))
  (test-assert (integer? (comparator-hash cmptr (version "a" 2 "c"))))
  (test-assert (<? cmptr (version 1 2 3) (version 1 11 3)))
  (test-assert (=? cmptr (version 1 2 3) (version 1 2 3)))
  (test-assert (>=? cmptr (version 1 11 3) (version 1 2 3))) )

(let ((ver1 (string->version "1.2.1")) (ver2 (string->version "1.2;1")))
  (test-assert (version=? ver1 ver2))
  (test-assert "1.2.1 <> 1.2;1" (not (version-strict=? ver1 ver2))) )
|#

;;

(let ((ht (make-hash-table version=? version-hash 10)))
  (hash-table-set! ht (version "a" 2 "c") 'one)
  (hash-table-set! ht (version 1 2 3 0) 'two)
  (test 'one (hash-table-ref ht (version "a" 2 "c")))
  (test 'two (hash-table-ref ht (version 1 2 3 0)))
  (test-error "not found" (hash-table-ref ht (version 'a 'd)))
  (let ((ver (string->version "1.2;1.0.0")))
    (test-assert "version-tail-zero influences hash"
      (not (= (version-hash ver) (parameterize ((version-tail-zero #t)) (version-hash ver))))) ) )

;;;

(test-end "Semantic Version")

(test-exit)
