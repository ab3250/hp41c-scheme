;;;; tests/state.scm -- remembering everything
;;;; hp41c-scheme v1.2.0 -- made by Claude AI

(import (scheme base)
        (scheme file)
        (scheme write)
        (test)
        (only (chicken file)
              create-directory delete-directory directory-exists?)
        (only (chicken process-context)
              set-environment-variable! unset-environment-variable!)
        (hp41 machine)
        (hp41 words)
        (hp41 calc)
        (hp41 state)
        (hp41 store)
        (hp41 terminal))

(define folder "test-scratch-folder")
(define (path name) (string-append folder "/" name))
(define (put name text)
  (create-directory (path "functions") #t)
  (when (file-exists? (path name)) (delete-file (path name)))
  (call-with-output-file (path name) (lambda (port) (display text port))))
(define (fresh)
  (when (directory-exists? folder) (delete-directory folder #t))
  (create-directory folder #t))

;; Save a calculator and start again from the same folder.
(define (again s c)
  (store-save! s c)
  (open-store folder))
(define (start) (open-store folder))
(define (after line) (press-line (store-calc (start)) line))
(define (shown c line) (calc-display (press-line c line)))
(define (press c . keys)
  (if (null? keys) c (apply press (calc-press c (car keys)) (cdr keys))))

(define busy
  (press-line new-calc
              "1 enter 2 enter 3 enter 4 5 * sto 07 -1.5e-20 sto 99
               sf 3 cf 29 sci 3 prgm lbl dbl \"Hi # 2\" 2 * x>y? st+ 05
               gto dbl prgm asn dbl ln asn sin 7 user alpha Hello"))

(test-group "a calculator as a list"
  (define back (data->calc (calc->data busy new-calc) new-calc))
  (define (both f) (list (f back) (f busy)))
  (define-syntax same
    (syntax-rules ()
      ((_ name f) (let ((pair (both f))) (test name (cadr pair) (car pair))))))
  (same "X" calc-display)
  (same "everything" (lambda (c) (calc->data c new-calc)))
  (same "registers" (lambda (c) (shown c "user rcl 7 rcl 99")))
  (same "stack lift" (lambda (c) (shown c "9 x<>y")))
  (same "flags" (lambda (c) (shown c "fs? 3")))
  (same "programs" calc-programs-text)
  (same "keys" (lambda (c) (list (calc-assigned c 'ln)
                                 (calc-assigned c #\7))))
  (same "USER" calc-user?)
  (same "ALPHA" (lambda (c) (machine-alpha (calc-machine c))))
  (test "it is only data" #t
        (let ((port (open-output-string)))
          (write (calc->data busy new-calc) port)
          (string? (get-output-string port))))
  (test-error "nonsense" (data->calc '(hello) new-calc))
  (test-error "bad step"
              (data->calc
               (map (lambda (item)
                      (if (and (pair? item) (eq? (car item) 'programs))
                          '(programs ((call nosuch)))
                          item))
                    (calc->data busy new-calc))
               new-calc)))

(test-group "a folder"
  (fresh)
  (let ((s (start)))
    (test "new folder, no news" #f (store-news s))
    (test "makes a functions folder" #t (file-exists? (path "functions")))
    (test "saves" #f (store-save! s busy))
    (test "and remembers" (calc-display busy)
          (calc-display (store-calc (start))))
    (test "half-written program without a name" "02 *"
          (calc-display
           (press (store-calc (again s (press new-calc 'prgm #\2 '*)))
                  'prgm)))
    (test "where you were" "01 2"
          (calc-line-text
           (store-calc (again s (press new-calc 'prgm #\2 '* 'bst))) 0))))

(test-group "function files"
  (fresh)
  (put "functions/a.txt" "lbl first second 1 + end")
  (put "functions/b.txt" "lbl second tenfold end")
  (put "functions/c.scm"
       "(import (scheme base) (hp41 user))
        (add-one-number 'tenfold (lambda (x) (* 10 x)))")
  (put "functions/notes.md" "not a function file")
  (test "loaded, in whatever order works" "51.0000"
        (calc-display (after "5 first")))
  (test "no news" #f (store-news (start)))
  ;; Save, then change the file: the file wins.
  (let ((s (start))) (store-save! s (store-calc s)))
  (put "functions/b.txt" "lbl second 100 * end")
  (test "a changed file counts" "501.0000" (calc-display (after "5 first")))
  ;; Change the program on the keypad: that wins.
  (let* ((s (start))
         (c (press-line (store-calc s) "gto second prgm sst 2 * prgm")))
    (store-save! s c))
  (test "so does a change on the keypad" "1,001.0000"
        (calc-display (after "5 first")))
  (let* ((s (start)))
    (store-save! s (press-line (store-calc s) "clp second")))
  (test "CLP brings back the file's version" "501.0000"
        (calc-display (after "5 first")))
  (put "functions/bad.txt" "lbl oops nosuch end")
  (test "a mistake is news" "bad.txt: unknown word: nosuch"
        (store-news (start)))
  (test "the rest still works" "501.0000" (calc-display (after "5 first"))))

(test-group "when things go wrong"
  (fresh)
  (put "state" "(hp41c-state (version 1) (stack")
  (test "damaged state is news" #t (string? (store-news (start))))
  (test "it is kept" #t (file-exists? (path "state.bad")))
  (test "and out of the way" #f (store-news (start)))
  (test "still a calculator" "7.0000" (calc-display (after "3 4 +")))
  (test "impossible folder" #t
        (string? (store-news (open-store "/proc/nowhere"))))
  (test "saving there says so" #t
        (string? (store-save! (open-store "/proc/nowhere") busy))))

(test-group "settings"
  (fresh)
  (put "functions/a.txt" "lbl a 1 end")
  (let ((s (start)))
    (store-save! s busy)
    (set-setting! s 'remember #f)
    (set-setting! s 'functions #f))
  (let ((s (start)))
    (test "kept" #f (setting s 'remember))
    (test "nothing remembered" "0.0000" (calc-display (store-calc s)))
    (test "nothing loaded" '() (calc-added-names (store-calc s)))
    (set-setting! s 'remember #t))
  (test "the old state was not lost" (calc-display busy)
        (calc-display (store-calc (start)))))

(test-group "command line"
  (unset-environment-variable! "HP41C_DIR")
  (test (list (default-folder)) (parse-arguments '()))
  (test '("/x" "a.txt" "b.scm")
        (parse-arguments '("a.txt" "--dir" "/x" "b.scm")))
  (test '("/x") (parse-arguments '("--dir=/x")))
  (set-environment-variable! "HP41C_DIR" "/from/env")
  (test "HP41C_DIR" '("/from/env") (parse-arguments '()))
  (test "--dir wins" '("/x") (parse-arguments '("--dir" "/x")))
  (set-environment-variable! "HP41C_DIR" "")
  (test "empty means not set" (list (default-folder)) (parse-arguments '()))
  (test #f (parse-arguments '("--help")))
  (test-error (parse-arguments '("--dir")))
  (test-error (parse-arguments '("--frobnicate"))))

(delete-directory folder #t)
(test-exit)
