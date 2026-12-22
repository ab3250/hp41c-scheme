;;;; streams.math.scm

;;;

(module (streams math)

(;export
  prime-number?
  stream-max
  stream-min
  stream-sum
  odd-numbers-stream
  even-numbers-stream
  cardinal-numbers-stream
  natural-numbers-stream
  prime-numbers-stream
  hamming-sequence-stream
  fibonacci-stream)

(import scheme
  (chicken base)
  (chicken type)
  (chicken syntax)
  streams
  (streams utils))

(include-relative "streams-math.incl")

) ;module (streams math)
