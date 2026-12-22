
;;
;; Verifying the cis package
;;

(import scheme (chicken base) (chicken format) test cis)

(define min-key 1) 
(define max-key 10000)

(define (++ x) (+ 1 x))
(define (-- x) (- x 1))

;; a hard-wired association between a key and a value
(define compute-assoc (lambda (key) (cons key (++ key))))

(test-group (sprintf  "loading a sequence [~A ... ~A] in ascending order" 
		      min-key max-key)
	    (let recur  ((i min-key) (t empty))
	      (let ((t1 (add i t)))
		(test (sprintf "in?  ~A t1" i) #t (in?  i t1))
		(if (< i max-key) (recur (++ i) t1))))
	    )

(test-group "set operations 1"
	    (let ((t (add 4 (add 1 (add 5 empty)))))
	      (test "adding elements out of order" '(5 4 1) (elements t)))

	    (let ((t1 (interval min-key (/ max-key 2)))
		  (t2 (interval (/ max-key 2) max-key)))

	      (test #t (in?  min-key t1))
	      (test #t (in?  (/ max-key 2) t1))
	      (test #f (in?  max-key t1))
	      (test #f (in?  (+ 1 (/ max-key 2)) t1))

	      (test #f (in?  min-key t2))
	      (test #t (in?  (/ max-key 2) t2))
	      (test #t (in?  max-key t2))
	      (test #t (in?  (+ 1 (/ max-key 2)) t2))
	      
	      (test #t (in?  min-key (union t1 t2)))
	      (test #t (in?  (/ max-key 2) (union t1 t2)))
	      (test #t (in?  max-key (union t1 t2)))
	      (test #t (in?  (+ 1 (/ max-key 2)) (union t1 t2)))

	      (test #f (in?  min-key (intersection t1 t2)))
	      (test #t (in?  (/ max-key 2) (union t1 t2)))
	      (test #f (in?  max-key (intersection t1 t2)))
	      (test #f (in?  (+ 1 (/ max-key 2)) (intersection t1 t2)))

	      (test #f (in?  min-key (difference (union t1 t2) t1)))
	      (test #f (in?  (/ max-key 2) (difference (union t1 t2) t1)))
	      (test #t (in?  max-key (difference (union t1 t2) t1)))
	      (test #t (in?  (+ 1 (/ max-key 2)) (difference (union t1 t2) t1)))
	      
	      (test #t (subset? t2 (union t1 t2)))
	      (test #t (subset? t1 (union t1 t2)))
	      
	      ))

(test-group "difference operations"

            (test "difference of an interval and a singleton"
                  '(1) (elements (difference (interval 1 2) (singleton 2))))
            (test "difference of non-overlapping ranges"
                  '(2) (elements (difference (interval 2 4) (interval 3 5))))
            (test "difference of non-overlapping ranges"
                  '(5) (elements (difference (interval 3 5) (interval 2 4))))
            )

(test-exit)
