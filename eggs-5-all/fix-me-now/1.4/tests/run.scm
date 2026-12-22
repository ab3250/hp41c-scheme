(import fix-me-now brev-separate srfi-1)

(unless
  (equal?
    '(and (she is buying) 1 stairway to heaven)
    (fix-me-now
      '(and (she buying) 1 stairway 2 heaven)
      "2 h"
      "to h"
      `((she unquote (fn (cons* x 'is y))))))
  (error "(fix-me-now (quote (and (she buying) 1 stairway 2 heaven)) \"2 h\" \"to h\" (quasiquote ((she unquote (fn (cons* x (quote is) y))))))"))

(unless
  (equal? '(a (b c (d (e f)))) (fix-me-now '(a (b c (d e f))) "e f" "(e f)"))
  (error "(fix-me-now (quote (a (b c (d e f)))) \"e f\" \"(e f)\")"))
