;;;;

(import test)

#| ;FIXME
(import (test-utils gloss basic))
(import (chicken format) (test-utils gloss format))
|#
(import (chicken format) (test-utils gloss))

(import (test-utils run))

(runid 'EGG-NAME "test-utils")
(test-group "runner"
  (test "default dir" "." (runid '*test-directory*))
  (test "default ext" "scm" (runid '*test-extension*))
  (test "empty test-lineup" '() (test-lineup))
  (glossf "run-ident: ~S" (run-ident))
)

(gloss "Should do nothing")
(run-tests)
