;;;; tests/keymap.scm -- tests for (hp41 keymap)
;;;; hp41c-scheme v0.5.0 -- made by Claude AI

(import (scheme base)
        (test)
        (hp41 calc)
        (hp41 keymap))

(define buttons (apply append button-rows))

(test-group "buttons"
  (test "every row is four wide" '(4 4 4 4 4 4 4)
        (map (lambda (row) (apply + (map button-width row))) button-rows))
  (test "every button does something" '()
        (let loop ((buttons buttons) (bad '()))
          (cond ((null? buttons) bad)
                ((calc-key? new-calc (button-key (car buttons)))
                 (loop (cdr buttons) bad))
                (else (loop (cdr buttons) (cons (car buttons) bad)))))))

(test-group "PC keyboard"
  (test "digit" #\7 (keyname->key "7"))
  (test "keypad digit" #\7 (keyname->key "KP_7"))
  (test "Return" 'enter (keyname->key "Return"))
  (test "keypad plus" '+ (keyname->key "KP_Add"))
  (test "capital letter" 'eex (keyname->key "E"))
  (test "function key is not a digit" #f (keyname->key "F1"))
  (test "unused key" #f (keyname->key "q"))
  (test "no name" #f (keyname->key "")))

(test-exit)
