(import test operations)

(define-predicate pare?)
(define-settable-operation kar)
(define-settable-operation kdr)

(define (kons x y)
  (object 
   #f
   ((pare? self) #t)
   ((kar self) x)
   ((kdr self) y)
   (((setter kar) self x2) (set! x x2))
   (((setter kdr) self y2) (set! y y2)) ) )

(define (funny-kons x y)
  (let ((k (kons x y)))
    (join
     (object 
      #f
      ((kar self) (* 2 (kar k)))
      ((print-object self port) (display "#<HAHA>" port)))
     k) ) )

(define fk1 (funny-kons 9 10))

(test-begin)

(test #f (pare? 33))
(define p (kons 3 4))
(test #t (pare? p))
(test 3 (kar p))
(test 4 (kdr p))
(set! (kar p) 100)
(test 100 (kar p))
(test #t (operation? kar))
(test #t (operation? setter))
(test #t (operation? (setter kar)))
(test #f (operation? car))
(test #f (operation? (setter car)))
(test #t (procedure? kar))
(test #f (procedure? (object)))
(test #t (procedure? (object car)))
(test 1 ((object car) '(1 2)))
(test #t (pare? fk1))
(test 18 (kar fk1))
(test 10 (kdr fk1))

(print p)
(print fk1)

(test-end)
(test-exit)
