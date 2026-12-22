(import preserve)
(define slow-plus (preserve 5 +))
(unless
  (equal? '(3 3) (list (slow-plus 1 2) (slow-plus 3 4)))
  (error "(list (slow-plus 1 2) (slow-plus 3 4))"))
