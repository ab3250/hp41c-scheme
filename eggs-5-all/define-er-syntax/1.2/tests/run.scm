(import define-er-syntax)

(define-er-syntax*
  (e-aif test yeah naw)
  `(,(rename 'let) ((it ,test)) (,(rename 'if) it ,yeah ,naw)))

(unless
  (equal? '6 (e-aif (+ 2 2) (+ 2 it) 5))
  (error "(e-aif (+ 2 2) (+ 2 it) 5)"))

(define-er-syntax*
  ((foo bar) `(,(rename 'quote) ,bar))
  ((foo baz quux) `(,(rename 'quote) (,baz ,quux))))

(unless (equal? 'beer (foo beer)) (error "(foo beer)"))

(unless (equal? '(orange soda) (foo orange soda)) (error "(foo orange soda)"))

(define-er-syntax*
  (ei-aif test yeah naw)
  (ir `(let ((,(except 'it) ,(except test)))
         (if ,(except 'it) ,(except yeah) ,(except naw)))))

(unless (equal? '8 (ei-aif (+ 4 4) it 9)) (error "(ei-aif (+ 4 4) it 9)"))

