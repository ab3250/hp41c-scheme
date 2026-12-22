;;;; levenshtein-sequence-string.scm -*- Scheme -*-
;;;; Kon Lovett, Mar '20
;;;; Kon Lovett, Apr '12
;;;; Kon Lovett, May '06

(include-relative "levenshtein-sequence-interface")

(module levenshtein-sequence-string SEQUENCE-OPER

(import scheme utf8
	(chicken base)
	(chicken type)
	(chicken fixnum)
	utf8-srfi-13
	(only (check-errors basic) define-check+error-type))

(include-relative "levenshtein-sequence-string.types")

;;;

(define-check+error-type sequence string?)

(define sequence-length string-length)

(define (sequence-prefix-length f s1 s2 . rest)
  (apply string-prefix-length s1 s2 rest) )

(define (sequence-suffix-length f s1 s2 . rest)
  (apply string-suffix-length s1 s2 rest) )

(define (sequence-for-each f s . rest)
  (let ((i 0))
    (apply string-for-each
           (lambda (c)
             (f i c)
             (set! i (fx+ i 1)))
           s rest) ) )

(define subsequence/shared substring/shared)

) ;module levenshtein-sequence-string
