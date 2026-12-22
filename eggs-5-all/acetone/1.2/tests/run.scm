(import acetone brev-separate srfi-1)

(unless
  (equal? '(1 2 3) (parse add1 (iota 3)))
  (error "(parse add1 (iota 3))"))

(unless
  (equal? '(0 0 2 2) (parse (fn (when (even? x) (values x x))) (iota 4)))
  (error "(parse (fn (when (even? x) (values x x))) (iota 4))"))

(unless
  (equal?
    '((0 1 2) (3 4 5) (6 7))
    (parse (fn (cond ((zero? (modulo x 3)) (values #:open x))
                     ((= 2 (modulo x 3)) (values x #:close))
                     (else x)))
           (iota 8)))
  (error "(parse (fn (cond ((zero? (modulo x 3)) (values #:open x)) ((= 2 (modulo x 3)) (values x #:close)) (else x))) (iota 8))"))

(unless
  (equal?
    '(((0 1) 2) ((3 4) 5) (6 7))
    (parse (fn (cond ((zero? (modulo x 3)) (values #:open x))
                     (else (values x #:close))))
           (iota 8)))
  (error "(parse (fn (cond ((zero? (modulo x 3)) (values #:open x)) (else (values x #:close)))) (iota 8))"))
