(module (srfi 180)
  (&json-error
   json-error?
   json-error-reason
   json-invalid-token
   json-nesting-depth-limit
   json-number-of-character-limit
   json-generator
   json-null?
   json-proc
   json-array-start
   json-array-end
   json-object-start
   json-object-end
   json-fold
   json-read
   json-lines-read
   json-sequence-read
   json-accumulator
   json-write)
  (import (scheme)
	  (chicken base)
          (chicken platform))
  (register-feature! 'srfi-180)
  (include-relative "srfi-180.impl.scm"))
