(define-library (phosphate test basic)
  (import (scheme base) (scheme write) (scheme char) (phosphate) (srfi 225) (srfi 64))
  (cond-expand
   (chicken-5 (import (chicken condition)))
   (else))
  (export test-fail/p test-return/p test-ref/p test-test/p test-delay/p
          test-eof/p test-satisfy/p test-advance/p test-==/p test-!==/p
          test-lv/p test-==seq/p test-one-of/p test-values/p test-and/p
          test-or/p test-if/p test-cond/p test-error/p test-as-error/p
          test-not/p test-lookahead/p test-many/p test-many-until/p
          test-inject/p
          test-handlers test-parameters)
  (include "basic.scm"))