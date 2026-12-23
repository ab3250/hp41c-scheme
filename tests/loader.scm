;;;; tests/loader.scm -- tests for functions loaded from files
;;;; hp41c-scheme v1.1.0 -- made by Claude AI

(import (scheme base)
        (scheme file)
        (scheme write)
        (test)
        (hp41 number)
        (hp41 stack)
        (hp41 words)
        (hp41 calc)
        (hp41 loader)
        (hp41 terminal))

;; Show every digit and no commas, so that results are easy to compare.
(define plain-calc
  (calc-press (calc-answer (calc-press new-calc 'cf) "29") 'all))

(define (shown c text) (calc-display (press-line c text)))

;; Write text to a scratch file, load it, and delete it again.
(define (load-text c name text)
  (call-with-output-file name (lambda (port) (display text port)))
  (dynamic-wind
   (lambda () #f)
   (lambda () (load-functions c name))
   (lambda () (delete-file name))))

(define (keys text) (load-text plain-calc "test-scratch.txt" text))
(define (code text)
  (load-text plain-calc "test-scratch.scm"
             (string-append "(import (scheme base) (hp41 user))" text)))

(define (error-from thunk)
  (guard (e ((error-object? e) (error->string e)))
    (thunk)
    #f))

(test-group "example text file"
  (let ((c (load-functions plain-calc "examples/functions.txt")))
    (test "cube" "8" (shown c "2 cube"))
    (test "cube of a negative" "-27" (shown c "-3 cube"))
    (test "c>f" "212" (shown c "100 c>f"))
    (test "f>c" "100" (shown c "212 f>c"))
    (test "uses an earlier function" "4.188790207" (shown c "1 volume"))
    (test "capitals" "8" (shown c "2 CUBE"))
    (test "addtax" "107" (shown c "7 sto 1 100 addtax"))
    (test "dist" "5" (shown c "1 1 4 5 dist"))
    (test "result is lifted" "13" (shown c "2 cube 5 +"))
    (test "original has no cube" "NONEXISTENT" (shown plain-calc "2 cube"))))

(test-group "example programs"
  (let ((c (load-functions plain-calc "examples/programs.txt")))
    (test "sumto" "5050" (shown c "100 sumto"))
    (test "a prime" "97" (shown c "97 prime?"))
    (test "not a prime" "7" (shown c "91 prime?"))
    (test "loan" "PAY 1199.10" (shown c "loan 200000 r/s 30 r/s 6 r/s"))))

(test-group "example Scheme file"
  (let ((c (load-functions plain-calc "examples/functions.scm")))
    (test "constant" "1.618033989" (shown c "phi"))
    (test "constant is pushed" "3.236067978" (shown c "2 phi *"))
    (test "cuberoot" "3" (shown c "27 cuberoot"))
    (test "cuberoot of a negative" "-2" (shown c "-8 cuberoot"))
    (test "fact" "3628800" (shown c "10 fact"))
    (test "fact too big" "OUT OF RANGE" (shown c "70 fact"))
    (test "fact of a fraction" "DATA ERROR" (shown c "1.5 fact"))
    (test "pi in a Scheme file" "4.188790205" (shown c "1 ball"))
    (test "hypot" "5" (shown c "3 4 hypot"))
    (test "stack function keeps Y" "10" (shown c "100 10 more x<>y -"))
    (test "LASTx is saved" "27" (shown c "27 cuberoot lastx"))))

(test-group "both kinds together"
  (let ((c (load-text (load-functions plain-calc "examples/functions.scm")
                      "test-scratch.txt"
                      "lbl twophi 2 * phi * end")))
    (test "keystrokes can use Scheme" "3.236067978" (shown c "1 twophi"))))

(test-group "loading again"
  (let ((c (load-text (keys "lbl twice 2 * end")
                      "test-scratch.txt"
                      "lbl twice enter + end lbl four twice twice end")))
    (test "replaced" "6" (shown c "3 twice"))
    (test "used" "12" (shown c "3 four"))
    (test "listed once" '(twice four)
          (let ((names (calc-function-names c)))
            (list-tail names (- (length names) 2))))))

(test-group "registers in text files"
  (let ((c (keys "lbl keep sto 05 end lbl more5 sto + 05 rcl 05 end
                  lbl swap3 rcl z end")))
    (test "sto and rcl" "12" (shown c "5 keep 7 more5"))
    (test "stack letter" "1" (shown c "1 2 3 swap3")))
  (test "missing number" "needs a number after it: sto"
        (error-from (lambda () (keys "lbl a sto end"))))
  (test "bad place" "cannot use this word after: sto hello"
        (error-from (lambda () (keys "lbl a sto hello end")))))

(test-group "mistakes in text files"
  (test "unknown word" "unknown word: entre"
        (error-from (lambda () (keys "lbl a entre end"))))
  (test "missing end" "missing end after lbl: a"
        (error-from (lambda () (keys "lbl a 1 + lbl b 2 + end"))))
  (test "missing lbl" "expected lbl but found: 1"
        (error-from (lambda () (keys "1 +"))))
  (test "no name" "lbl needs a name"
        (error-from (lambda () (keys "lbl"))))
  (test "number as a name" "a number cannot be a name: 5"
        (error-from (lambda () (keys "lbl 5 1 end"))))
  (test "built-in name" "name is built in: enter"
        (error-from (lambda () (keys "lbl enter 1 end"))))
  (test "no such label" "no lbl for gto 05 in: a"
        (error-from (lambda () (keys "lbl a gto 05 end"))))
  (test "no such program" "unknown word: b"
        (error-from (lambda () (keys "lbl a gto b end"))))
  (test "no such file" "no such file"
        (error-from (lambda () (load-functions plain-calc "nowhere.txt")))))

(test-group "mistakes in Scheme files"
  (test "found when run" "f: unbound variable: nosuch"
        (shown (code "(add-one-number 'f (lambda (x) (nosuch x)))") "1 f"))
  (test "stack kept" "7"
        (let ((c (code "(add-one-number 'f (lambda (x) (car x)))")))
          (shown (press-line c "7 f") "back")))
  (test "not a number" "DATA ERROR"
        (shown (code "(add-one-number 'f (lambda (x) 'oops))") "1 f"))
  (test "square root of a negative" "DATA ERROR"
        (shown (code "(import (scheme inexact)) (add-one-number 'f sqrt)") "-4 f"))
  (test "your own pi wins" "3"
        (shown (code "(define pi 3) (add-one-number 'f (lambda (x) (* pi x)))")
               "1 f"))
  (test "not a stack" "f: did not return a stack"
        (shown (code "(add-stack-function 'f (lambda (s) 1))") "f"))
  (test "found while loading" "unbound variable: nosuch"
        (error-from (lambda () (code "(nosuch)"))))
  (test "built-in name" "name is built in: +"
        (error-from (lambda () (code "(add-constant '+ 1)"))))
  (test "a failed load leaves nothing behind" "NONEXISTENT"
        (begin
          (error-from (lambda () (code "(add-constant 'k 1) (nosuch)")))
          (shown (code "(add-constant 'j 2)") "k"))))

(test-exit)
