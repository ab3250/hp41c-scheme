;;;; uuid-lib-test.scm

(import test)
(import (only (chicken format) format) (test-utils gloss))

;;
(import (chicken condition))
(import (chicken fixnum))
(import (chicken gc))

(test-begin "Uuid-Lib")

(import uuid-lib)

(cond-expand
  (compiling
    (glossln)
    (gloss "**********")
    (gloss "*")
    (gloss "* Expect Compiler Warnings!")
    (gloss "*")
    (gloss "**********") )
  (else) )

(test-group "Common API"

  (test-assert (uuid? (make-uuid)))
  (test #f (uuid-variant (make-uuid)))
  (test-assert (uuid-null? (make-uuid)))

  (test-assert (uuid? (make-uuid 'V1)))
  (test 'v1 (uuid-variant (make-uuid 'V1)))
  (test-assert (not (uuid-null? (make-uuid 'V1))))

  (test-assert (uuid? (make-uuid 'time)))
  (test 'v1 (uuid-variant (make-uuid 'time)))
  (test-assert (not (uuid-null? (make-uuid 'time))))

  (test-assert (uuid? (make-uuid 'V4)))
  (test 'v4 (uuid-variant (make-uuid 'V4)))
  (test-assert (not (uuid-null? (make-uuid 'V4))))

  (test-assert (uuid? (make-uuid 'random)))
  (test 'v4 (uuid-variant (make-uuid 'random)))
  (test-assert (not (uuid-null? (make-uuid 'random))))

  (test-assert (uuid-null? (uuid-clear! (make-uuid 'V4))))

  (let* ((tuuid (make-uuid 'V4))
         (cuuid (uuid-copy tuuid)) )
    (test-assert "uuid-copy =" (uuid=? tuuid cuuid))
    (test-assert "uuid-copy !eq" (not (eq? tuuid cuuid))) )

  (test-assert "A uuid is = & <= & >= to itself"
    (let ((tuuid (make-uuid 'random)))
      (and (uuid=? tuuid tuuid)
           (uuid<=? tuuid tuuid)
           (uuid>=? tuuid tuuid))))

  (test-assert "A !null uuid is \"unique\"" (not (uuid=? (make-uuid 'V1) (make-uuid 'V1))))
  (test-assert "A !null uuid is \"unique\"" (not (uuid=? (make-uuid 'V4) (make-uuid 'V4))))
  (test-assert "A null uuid is not \"unique\"" (uuid=? (make-uuid) (make-uuid)))

  (test-assert "External form of uuid"
    (let ((tuuid (make-uuid 'V1)))
      (uuid=? tuuid (string->uuid (uuid->string tuuid)))))

  (test "Finalizer"
    #t
    (condition-case (number? (gc))
      (v () ((condition-property-accessor 'exn 'message) v))))
)

(test-group "Hash API"
  (let ((t1 (make-uuid 'v1))
        (r1 (make-uuid 'v4)) )
    (test-assert "fixnum hash" (fixnum? (uuid-hash t1)))
    (test-assert "fixnum hash" (fixnum? (uuid-hash r1)))
    (test-assert "32bit hash" (fx<= (uuid-hash t1) most-positive-fixnum))
    (test-assert "32bit hash" (fx<= (uuid-hash r1) most-positive-fixnum)) )
)

(test-group "Specific API"

  (test #f (uuid-variant (make-uuid)))
  (test 'v1 (uuid-variant (make-uuid 'v1)))
  (test 'v4 (uuid-variant (make-uuid 'v4)))

  (test-assert "A uuid is unique" (not (uuid=? (uuid-generate) (uuid-generate))))

  (test "clear! resets variant" #f (uuid-variant (uuid-clear! (make-uuid 'V4))))

  (let ((tuuid (uuid-generate)))
    (test-assert "unparse - parse generated default (#f)"
                 (uuid=? tuuid (uuid-parse (uuid-unparse tuuid 'lower))))
    (test "same variant"
          (uuid-variant tuuid)
          (uuid-variant (uuid-parse (uuid-unparse tuuid 'lower)))) )

  (let ((tuuid (uuid-generate 'v4)))
    (test-assert "unparse - parse v4"
                 (uuid=? tuuid (uuid-parse (uuid-unparse tuuid))))
    (test 'v4
          (uuid-variant (uuid-parse (uuid-unparse tuuid))))
    (test "same variant"
          (uuid-variant tuuid)
          (uuid-variant (uuid-parse (uuid-unparse tuuid)))) )
)

;generates compiler warnings
(test-group "Error caught correctly"
  (test "generate"
    "bad argument type - invalid variant; #f or symbol 'v[0..15]"
    (condition-case (uuid-generate 2)
      (v () ((condition-property-accessor 'exn 'message) v))))

  (test "unparse"
    "bad argument type - invalid case; #f, upper, or lower"
    (condition-case (uuid-unparse (uuid-generate) 2)
      (v () ((condition-property-accessor 'exn 'message) v))))
)

(test-end "Uuid-Lib")

(test-exit)
