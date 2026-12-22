;;;;

(import test)

#; ;FIXME
(import (chicken format) (test-utils gloss format) (test-utils gloss basic))
(import (chicken format) (test-utils gloss))

(import (test-utils run))

;Must set 1st thing
(runid 'EGG-NAME "test-utils")

(test-group "runner"
  (test "default dir" "." (runid '*test-directory*))
  (test "default ext" "scm" (runid '*test-extension*))
  (test "empty test-lineup" '() (test-lineup))
  (glossf "run-ident: ~S" (run-ident))
  (test-group "level 1"
    (gloss "level 1 (before 1st test)")
    (for-each
      (lambda (id) (test (string-append "empty " (symbol->string id)) '() (runid id)))
      '(*csi-options*
        *csi-excl-options*
        *csc-options*
        *csc-excl-options*
        *test-excl-names*))
    (gloss "level 1 (after 1st test)")
    (test "lexo test order" string<? (runid '*test-order*))
    (test-group "level 2"
      (gloss "level 2 (before 1st test)")
      (test "test-utils" (runid 'EGG-NAME))
      (gloss "level 2 (after 1st test)")
    )
  )
)

(gloss "Should do nothing; no test file(s)")
(run-tests)
