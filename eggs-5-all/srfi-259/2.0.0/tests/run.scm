#| Copyright (C) 2025 Peter McGoron
 |
 | Permission is hereby granted, free of charge, to any person obtaining a
 | copy of this software and associated documentation files (the
 | "Software"), to deal in the Software without restriction, including
 | without limitation the rights to use, copy, modify, merge, publish,
 | distribute, sublicense, and/or sell copies of the Software, and to
 | permit persons to whom the Software is furnished to do so, subject to
 | the following conditions:
 |
 | The above copyright notice and this permission notice (including the
 | next paragraph) shall be included in all copies or substantial portions
 | of the Software.
 |
 | THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS
 | OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
 | MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.

 | IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY
 | CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
 | TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE
 | SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 |#

(import test
        (chicken condition)
        (chicken gc)
        (extensions srfi 259)
        (srfi 229))

(cond-expand
 (chicken-5 (import r7rs))
 (else))

(test-begin "SRFI 259")

(define-procedure-tag tag-foo tag-foo? get-tag-foo)
(define-procedure-tag tag-baz tag-baz? get-tag-baz)

(test-group "tagging lambdas"
  (let* ((var 100)
         (tagged (tag-foo 'bar (lambda (x)
                                 (set! var (+ var x))
                                 var))))
    (gc #t)
    (test-assert "tag-foo is tag-foo?" (tag-foo? tagged))
    (gc #t)
    (test "get-tag-foo returns tagged value" 'bar (get-tag-foo tagged))
    (gc #t)
    (test "var is previous value" 100 var)
    (gc #t)
    (test "tagged procedure is callable" 110 (tagged 10))
    (gc #t)
    (test "var has changed" 110 var)
    (gc #t)
    (test-assert "not tag-baz?" (not (tag-baz? tagged)))
    (gc #t)
    (test "get-tag-baz raises an exception"
          'assertion
          (condition-case (begin (get-tag-baz tagged) 'success)
                          ((exn assertion) 'assertion)
                          (exn () 'error)))
    (gc #t)
    (test-group "tagged again"
      (let ((tagged-again (tag-foo 'quux tagged)))
        (gc #t)
        (test-assert "tagging again retains tag-foo?" (tag-foo? tagged-again))
        (gc #t)
        (test "tagging again sets new value" 'quux (get-tag-foo tagged-again))
        (gc #t)
        (test "tagging again retains old value in previous procedure" 'bar (get-tag-foo tagged))
        (gc #t)
        (test-assert "the procedures not eqv?" (not (eqv? tagged tagged-again)))
        (gc #t)
        (test "tagging again returns a procedure" 150 (tagged 40))
        (gc #t)
        (test "var has changed" 150 var)
        (gc #t)))
    (test-group "tagged baz"
      (let ((tagged-baz (tag-baz 'corge tagged)))
        (test-assert "tag-baz?" (tag-baz? tagged-baz))
        (gc #t)
        (test-assert "tag-baz and tag-foo?" (tag-foo? tagged-baz))
        (gc #t)
        (test "retains get-tag-foo" 'bar (get-tag-foo tagged-baz))
        (gc #t)
        (test "retains get-tag-baz" 'corge (get-tag-baz tagged-baz))
        (gc #t)
        (test-assert "previous procedure is not tag-baz?" (not (tag-baz? tagged)))
        (gc #t)))))

(test-group "tagging imported procedures"
  (let* ((tagged (tag-foo 'foo +))
         (tagged (tag-baz 'baz tagged)))
    (test-assert "not tag-foo?" (not (tag-foo? +)))
    (gc #t)
    (test-assert "not tag-baz?" (not (tag-baz? +)))
    (gc #t)
    (test-assert "tag-foo?" (tag-foo? tagged))
    (gc #t)
    (test-assert "tag-baz?" (tag-baz? tagged))
    (gc #t)
    (test "operationally the same procedure?"
          (+ 50 50)
          (tagged 50 50))
    (gc #t)
    (test "get-tag-foo" 'foo (get-tag-foo tagged))
    (gc #t)
    (test "get-tag-baz" 'baz (get-tag-baz tagged))
    (gc #t)))

(define-syntax raises-type-error
  (syntax-rules ()
    ((raises-type-error name expr)
     (begin
       (test name
             'type
             (condition-case (begin expr 'success)
                             ((exn type) 'type)
                             (var () (display (condition->list var)) 'error)))
       (gc #t)))))

(test-group "predicates on other objects"
  (test-assert "integers are not tagged" (not (tag-foo? 0)))
  (gc #t)
  (raises-type-error "integers are not tagged" (tag-foo 'data 0))
  (test-assert "strings are not tagged" (not (tag-foo? "hello")))
  (gc #t)
  (raises-type-error "strings are not tagged" (tag-foo 'data "hello"))
  (test-assert "bytevectors are not tagged" (not (tag-foo? #u8(1 2 3 4))))
  (gc #t)
  (raises-type-error "bytevectors are not tagged" (tag-foo 'data #u8(1 2 3 4)))
  (test-assert "vectors are not tagged" (not (tag-foo? #(call/cc))))
  (gc #t)
  (raises-type-error "vectors are not tagged" (tag-foo 'data #(call/cc)))
  (test-assert "lists are not tagged" (not (tag-foo? '(1 2 3 4))))
  (gc #t)
  (raises-type-error "lists are not tagged" (tag-foo 'data '(1 2 3 4))))

(test-group "define-procedure-tag is a define form"
  (let ()
    (define (square x) (* x x))
    (define-procedure-tag tag-order tag-order? get-tag-order)
    (define tagged-square (tag-order 2 square))
    (define-procedure-tag tag-pure tag-pure? get-tag-pure)
    (define tagged-square (tag-pure #t tagged-square))
    (test-assert "square is tag-order?" (tag-order? tagged-square))
    (gc #t)
    (test-assert "square is tag-pure?" (tag-pure? tagged-square))
    (gc #t)
    (test "square order" 2 (get-tag-order tagged-square))
    (gc #t)
    (test-assert "square pure" (get-tag-pure tagged-square))
    (gc #t)
    (test-assert "is a procedure?" (procedure? tagged-square))
    (gc #t)
    (test "square value" (tagged-square 10) (square 10))
    (gc #t)))

(test-end "SRFI 259")

(test-begin "SRFI 259 extensions")

(define/this (try-this this x)
  (when (tag-foo? this)
    (set! x (+ x (get-tag-foo this))))
  (when (tag-baz? this)
    (set! x (+ x (get-tag-baz this))))
  x)

(test "no tag" 10 (try-this 10))
(gc #t)

(define new-try-this (tag-foo 10 try-this))
(test "with tag-foo" 20 (new-try-this 10))
(gc #t)

(test "does not affect the one with no tag" 10 (try-this 10))
(gc #t)

(define new-new-try-this (tag-baz 20 new-try-this))
(test "with tag-baz" 40 (new-new-try-this 10))
(gc #t)

(test "does not affect the one with tag-foo" 20 (new-try-this 10))
(gc #t)

(test "does not affect the one with no tag" 10 (try-this 10))
(gc #t)

(test-end "SRFI 259 extensions")

;; Copyright (C) Marc Nieper-Wißkirchen (2021).  All Rights Reserved.

;; Permission is hereby granted, free of charge, to any person
;; obtaining a copy of this software and associated documentation
;; files (the "Software"), to deal in the Software without
;; restriction, including without limitation the rights to use, copy,
;; modify, merge, publish, distribute, sublicense, and/or sell copies
;; of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:

;; The above copyright notice and this permission notice shall be
;; included in all copies or substantial portions of the Software.

;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
;; BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
;; ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
;; CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.


(test-begin "SRFI-229")

(define f
  (lambda/tag 42
      (x)
    (* x x)))

(test #t (procedure/tag? f))
(test 9 (f 3))
(test 42 (procedure-tag f))

(define f*
  (lambda/tag 43
      (x)
    (* x x)))

(test #f (eqv? f f*))

(define g
  (let ((y 10))
    (lambda/tag y ()
	(set! y (+ y 1))
	y)))

(test 10 (procedure-tag g))
(test 10 (let ((y 9)) (procedure-tag g)))
(test 11 (g))
(test 10 (procedure-tag g))

(define h
  (let ((box (vector #f)))
    (case-lambda/tag box
      (() (vector-ref box 0))
      ((val) (vector-set! box 0 val)))))

(h 1)
(test 1 (vector-ref (procedure-tag h) 0))
(test 1 (h))

(test-begin "SRFI-229 and 259 do not conflict")
(let ((proc (tag-foo 'foo (lambda/tag 'bar (x) x))))
  (test-assert (tag-foo? proc))
  (test-assert (procedure/tag? proc))
  (test 'foo (get-tag-foo proc))
  (test 'bar (procedure-tag proc)))
(test-end)


(test-end)


(test-exit)
