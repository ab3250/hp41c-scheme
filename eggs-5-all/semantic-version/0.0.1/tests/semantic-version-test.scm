;;;; semantic-version-test.scm  -*- Scheme -*-
;;;; Kon Lovett, Apr '21

(import test)
(import (only (chicken format) format))
(include "test-gloss.incl")

(test-begin "Semantic Version")

;;;

(import semantic-version)

(test-error (make-version 'a 2 #\c))
(test-assert (version? (make-version 'a 2 "c")))

;assumes 1st is always "."
(test (make-version 'a 2 "c") (string->version "a.2.c"))

(test 3 (version-depth (make-version 'a 2 "c")))

(test-assert (version? (string->version "a.2,c")))
(test "a.2,c" (version->string (string->version "a.2,c")))
(let ((ver "a.2,c"))
  (test '("a" 2 "c") (version-parts (string->version ver)))
  (test '(#\. #\,) (version-puncs (string->version ver))) )

(test "inc of -# is dec" (make-version "a" 1 "c") (version-inc (make-version "a" 2 "c") 1 -1))
(test "def inc elm is last" (make-version 1 2 4) (version-inc (make-version 1 2 3)))

(test-assert (negative? (version-compare (make-version 1 2 3) (make-version 1 11 3))))
(test-assert (positive? (version-compare (make-version 1 11 3) (make-version 1 2 3))))
(test-assert (zero? (version-compare (make-version 1 2 3) (make-version 1 2 3))))

(test-assert (negative? (version-compare (make-version 1 2 3) (make-version 1 2 3 0) #t)))
(test-assert (zero? (version-compare (make-version 1 2 3) (make-version 1 2 3 0))))

(test '("a" #\. 2 #\, "c") (version->list (list->version '("a" #\. 2 #\, "c"))))

(test (string->version "a.2.c,27-X") (version-extend (make-version 'a 2 "c") #\, 27 #\- 'X))

(test (make-version 'a 2 "c" 0 0) (version-depth+ (make-version 'a 2 "c") 2 0))
(test (make-version 'a) (version-depth- (make-version 'a 2 "c") 2))

;;

(import (srfi 128))

(let ((cmptr (version-comparator)))
  (test-assert (comparator-test-type cmptr (make-version "a" 2 "c")))
  (test-assert (integer? (comparator-hash cmptr (make-version "a" 2 "c"))))
  (test-assert (<? cmptr (make-version 1 2 3) (make-version 1 11 3)))
  (test-assert (=? cmptr (make-version 1 2 3) (make-version 1 2 3)))
  (test-assert (>=? cmptr (make-version 1 11 3) (make-version 1 2 3))) )

;;

(import (srfi 69))

(let ((ht (make-hash-table version=? version-hash 10)))
  (hash-table-set! ht (make-version "a" 2 "c") 'one)
  (hash-table-set! ht (make-version 1 2 3 0) 'two)
  (test 'one (hash-table-ref ht (make-version "a" 2 "c")))
  (test 'two (hash-table-ref ht (make-version 1 2 3 0)))
  (test-error "not found" (hash-table-ref ht (make-version 'a 'd))) )

;;;

(test-end "Semantic Version")

(test-exit)
