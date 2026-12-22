(module (hermes)
    (make-hermes-object
     make-messages
     messages-add!
     messages-delete!
     messages-direct-lookup
     messages-parent-lookup
     messages-handle
     get-handler
     make-resender
     run-with-error-checking)
  (import (chicken base))
  (include-relative "hermes-impl.scm"))
