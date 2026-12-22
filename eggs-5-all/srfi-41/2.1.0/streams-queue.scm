;;;; streams-queue.scm  -*- Scheme -*-

(module streams-queue

(;export
  ;original
  queue-null
  queue-null?
  queue-cons
  queue-head
  queue-tail
  ;extras
  make-queue
  queue)

(import scheme
  (chicken base)
  (chicken fixnum)
  (chicken type)
  (chicken syntax)
  (only type-checks check-pair)
  streams)

(include-relative "streams-queue.incl")

) ;streams-queue
