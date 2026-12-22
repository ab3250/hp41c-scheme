;;;; tests/keymap.scm -- tests for (hp41 keymap)
;;;; hp41c-scheme v0.7.0 -- made by Claude AI

(import (scheme base)
        (test)
        (hp41 calc)
        (hp41 keymap))

(define buttons (apply append button-rows))

;; A key must be SHIFT, a note for later, or something the calculator
;; knows.
(define (good-key? key)
  (or (eq? key 'shift) (string? key) (calc-key? new-calc key)))

(define (bad-labels shifted?)
  (let loop ((buttons buttons) (bad '()))
    (cond ((null? buttons) bad)
          ((good-key? (button-key (car buttons) shifted?))
           (loop (cdr buttons) bad))
          (else (loop (cdr buttons)
                      (cons (button-label (car buttons) shifted?) bad))))))

(test-group "buttons"
  (test "every row is 20 units wide" '(20 20 20 20 20 20 20 20)
        (map (lambda (row) (apply + (map button-width row))) button-rows))
  (test "how many" 35 (length buttons))
  (test "every key is known" '() (bad-labels #f))
  (test "every shifted key is known" '() (bad-labels #t)))

(test-group "PC keyboard"
  (test "digit" #\7 (keyname->key "7"))
  (test "keypad digit" #\7 (keyname->key "KP_7"))
  (test "Return" 'enter (keyname->key "Return"))
  (test "keypad plus" '+ (keyname->key "KP_Add"))
  (test "capital letter" 'eex (keyname->key "E"))
  (test "function key is not a digit" #f (keyname->key "F1"))
  (test "unused key" #f (keyname->key "q"))
  (test "no name" #f (keyname->key "")))

(test-group "stack letters"
  (test "five buttons have one" '(l t x y z)
        (let loop ((buttons buttons) (found '()))
          (cond ((null? buttons) (reverse found))
                ((button-letter (car buttons))
                 => (lambda (letter)
                      (loop (cdr buttons) (cons letter found))))
                (else (loop (cdr buttons) found)))))
  (test "PC key" 'y (keyname->letter "Y"))
  (test "not a letter" #f (keyname->letter "q")))

(test-exit)
