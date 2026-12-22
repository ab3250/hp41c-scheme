(module foof-loop
  (loop lazy-loop listing listing-reverse listing! listing-into!
   appending appending-reverse summing multiplying maximizing minimizing
   in-list (in-lists %cars&cdrs) in-vector in-vector-reverse in-string in-string-reverse
   in-port in-file up-from down-from)

(import scheme (only (chicken base) include) srfi-11)

(include "syn-param.scm")
(include "foof-loop.scm")
)
