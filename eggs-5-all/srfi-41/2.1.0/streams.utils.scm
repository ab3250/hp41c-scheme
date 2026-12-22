;;;; streams.utils.scm

(module (streams utils)

(;export
  stream-intersperse
  stream-permutations
  file->stream
  stream-split
  stream-unique
  stream-fold-one
  stream-member
  stream-merge
  stream-partition
  stream-finds
  stream-find
  stream-remove
  stream-every
  stream-any
  stream-and
  stream-or
  stream-fold-right
  stream-fold-right-one
  stream-assoc
  stream-equal?
  stream-quick-sort
  stream-insertion-sort
  stream-merge-sort
  stream-maximum
  stream-minimum
  binary-tree-same-fringe?)

(import scheme
  (chicken base)
  (chicken type)
  (chicken syntax)
  (only type-checks
    check-list check-procedure
    check-string check-natural-integer)
  streams)

(include-relative "streams-utils.incl")

) ;module (streams utils)
