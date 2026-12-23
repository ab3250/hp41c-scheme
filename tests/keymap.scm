;;;; tests/keymap.scm -- tests for (hp41 keymap)
;;;; hp41c-scheme v0.8.0 -- made by Claude AI

(import (scheme base)
        (test)
        (hp41 calc)
        (hp41 keymap))

(define buttons (apply append button-rows))

;; A key must work, or have a note, or be one the window looks after.
(define (good-key? key)
  (or (memv key '(shift catalog)) (key-note key) (calc-key? new-calc key)))

(define (bad-labels shifted?)
  (let loop ((buttons buttons) (bad '()))
    (cond ((null? buttons) bad)
          ((good-key? (button-key (car buttons) shifted?))
           (loop (cdr buttons) bad))
          (else (loop (cdr buttons)
                      (cons (button-label (car buttons) shifted?) bad))))))

;; Things that are in a list more than once.
(define (repeated things)
  (cond ((null? things) '())
        ((memv (car things) (cdr things))
         (cons (car things) (repeated (cdr things))))
        (else (repeated (cdr things)))))

(define (present things)
  (cond ((null? things) '())
        ((car things) (cons (car things) (present (cdr things))))
        (else (present (cdr things)))))

;; USER, PRGM, ALPHA and SHIFT are the same with and without SHIFT.
(define (all-keys)
  (append (map (lambda (b) (button-key b #f)) buttons)
          (present (map (lambda (b)
                          (let ((key (button-key b #t)))
                            (and (not (eqv? key (button-key b #f))) key)))
                        buttons))))

(test-group "buttons"
  (test "every row is 20 units wide" '(20 20 20 20 20 20 20 20 20)
        (map (lambda (row) (apply + (map button-width row))) button-rows))
  (test "how many" 38 (length buttons))
  (test "every key is known" '() (bad-labels #f))
  (test "every shifted key is known" '() (bad-labels #t))
  (test "every key is different" '() (repeated (all-keys)))
  (test "a whole alphabet" (string->list "ABCDEFGHIJKLMNOPQRSTUVWXYZ")
        (let ((letters (present (map (lambda (b) (button-text b #f))
                                     buttons))))
          (let loop ((letters letters) (found '()))
            (cond ((null? letters) (reverse found))
                  ((char<=? #\A (car letters) #\Z)
                   (loop (cdr letters) (cons (car letters) found)))
                  (else (loop (cdr letters) found)))))))

(test-group "PC keyboard"
  (test "digit" #\7 (keyname->key "7"))
  (test "keypad digit" #\7 (keyname->key "KP_7"))
  (test "Return" 'enter (keyname->key "Return"))
  (test "keypad plus" '+ (keyname->key "KP_Add"))
  (test "capital letter" 'eex (keyname->key "E"))
  (test "function key is not a digit" #f (keyname->key "F1"))
  (test "unused key" #f (keyname->key "j"))
  (test "no name" #f (keyname->key "")))

(test-group "PC keyboard in ALPHA mode"
  (test "letter" #\C (keyname->char "c"))
  (test "digit" #\7 (keyname->char "KP_7"))
  (test "greater" #\> (keyname->char "greater"))
  (test "space" #\space (keyname->char "space"))
  (test "Return types nothing" #f (keyname->char "Return")))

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
