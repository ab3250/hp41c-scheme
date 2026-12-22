(import
  test
  (rename coin-change
          (coin-change coin-change%)
          (coin-change/unlimited coin-change/unlimited%))
  )

(define (sum-mult solution)
  (foldl (lambda (sum denom.count)
           (+ sum (* (car denom.count) (cdr denom.count))))
         0 solution))

(define ((check coin-change) has-solution? target denominations)
  (receive (solution memo) (coin-change target denominations)
    (and (eq? has-solution? (not (not solution)))
         (or (not solution)
             (= target (sum-mult solution))))))

(define coin-change (check coin-change%))
(define coin-change/unlimited (check coin-change/unlimited%))

(define-syntax test-every
  (syntax-rules ()
    ((test-every check (id args ...) ...)
     (test-group (symbol->string 'check)
       (test-assert (number->string id) (check args ...))
       ...))))

; id has-solution? target denominations
(test-every
  coin-change
  (0 #t 765 '((50 . 123) (10 . 456) (5 . 789)))
  (1 #f 767 '((50 . 123) (10 . 456) (5 . 789)))
  (2 #f 1000 '((50 . 1) (10 . 2) (5 . 3)))
  )

(test-every
  coin-change/unlimited
  (0 #t 765 '(50 10 5))
  (1 #f 767 '(50 10 5))
  (2 #t 1000 '(50 10 5))
  )

(test-exit)
