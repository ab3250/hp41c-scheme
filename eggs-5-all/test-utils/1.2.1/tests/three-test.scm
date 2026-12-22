;;;;

(import test)

#; ;FIXME
(import (chicken format) (test-utils gloss format) (test-utils gloss basic))
(import (chicken format) (test-utils gloss))

(gloss "Hello 3")

(test-exit)
