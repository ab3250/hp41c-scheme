;;;; tests/program.scm -- running, writing and saving programs
;;;; hp41c-scheme v1.1.0 -- made by Claude AI

(import (scheme base)
        (scheme file)
        (test)
        (hp41 machine)
        (hp41 words)
        (hp41 calc)
        (hp41 loader)
        (hp41 terminal))

(define plain-calc
  (calc-press (calc-answer (calc-press new-calc 'cf) "29") 'all))

(define (with text) (calc-add-programs plain-calc (split-words text)))
(define (run text line) (calc-display (press-line (with text) line)))

;; Press keys.  A string stands for its letters, one after another.
(define (press c . keys)
  (cond ((null? keys) c)
        ((string? (car keys))
         (apply press c (append (string->list (car keys)) (cdr keys))))
        (else (apply press (calc-press c (car keys)) (cdr keys)))))

(test-group "questions from the keyboard"
  (test "YES" (run "" "3 3 x=y?"))
  (test "NO" (run "" "3 4 x>y? x<y?"))
  (test "YES" (run "" "3 4 x>y?"))
  (test "YES" (run "" "0 x=0?"))
  (test "NO" (run "" "0 x!=0?")))

(test-group "do if true"
  (test "yes does the next step" "11"
        (run "lbl a x=0? 11 end" "0 a"))
  (test "no skips it" "5" (run "lbl a x=0? 11 end" "5 a"))
  (test "flag" "1" (run "lbl a 0 fs? 01 1 end" "sf 1 a"))
  (test "no flag" "0" (run "lbl a 0 fs? 01 1 end" "a"))
  (test "no at the end" "5" (run "lbl a x=0? end" "5 a"))
  (test "absolute value" "3" (run "lbl a x<0? chs end" "-3 a")))

(test-group "jumps and loops"
  ;; 1 + 2 + ... + 100
  (define sum "lbl sum 1.1 sto 01 0 lbl 05 rcl 01 int + isg 01 gto 05 end")
  (define fact "lbl f sto 00 1 lbl 01 rcl 00 * dse 00 gto 01 end")
  (test "forward" "2" (run "lbl a 2 gto 01 3 lbl 01 end" "a"))
  (test "DSE loop: 10!" "3628800" (run fact "10 f"))
  (test "ISG loop" "5050" (run sum "sum"))
  (test "ISG with a step: 1 3 5 7 9" "25"
        (run "lbl a 1.00902 sto 01 0 lbl 05 rcl 01 int + isg 01 gto 05 end"
             "a"))
  (test "long loop" "50005000"
        (run "lbl a sto 00 0 lbl 05 rcl 00 + dse 00 gto 05 end" "10000 a"))
  (test "GTO another program" "7" (run "lbl a gto b end lbl b 7 end" "a")))

(test-group "calling"
  (test "RTN comes back" "13"
        (run "lbl a xeq 01 1 + rtn lbl 01 12 rtn end" "a"))
  (test "another program" "9" (run "lbl a b 1 + end lbl b 8 end" "a"))
  (test "two levels" "25"
        (run "lbl a b b end lbl b c 1 + end lbl c 10 + 1 + end" "1 a"))
  (test "calling itself for ever" "TOO MANY XEQ" (run "lbl a a end" "a"))
  (test "words go on afterwards" "10" (run "lbl a 8 end" "a 2 +")))

(test-group "stopping"
  (define c (with "lbl a 1 stop 2 + end"))
  (test "STOP" "1" (calc-display (press-line c "a")))
  (test "R/S goes on" "3" (calc-display (press-line c "a r/s")))
  (test "with a number keyed in" "7" (calc-display (press-line c "a 5 r/s")))
  (test "R/S again starts at the top" "1"
        (calc-display (press-line c "a r/s r/s")))
  (test "PROMPT shows the text" "SIDE?"
        (calc-display (press-line (with "lbl a \"SIDE?\" prompt x^2 end")
                                  "a")))
  (test "and waits" "25"
        (calc-display (press-line (with "lbl a \"SIDE?\" prompt x^2 end")
                                  "a 5 r/s")))
  (test "VIEW does not stop it" "8"
        (calc-display (press (press-line (with "lbl a 5 sto 1 view 1 3 + end")
                                         "a")
                             'back)))
  (test "PSE" #t (calc-paused? (calc-run (with "lbl a 1 pse 2 end") 'a)))
  (test "and on" "2"
        (calc-display (calc-resume (calc-run (with "lbl a 1 pse 2 end") 'a))))
  (test "BEEP" #t (calc-beep? (calc-run (with "lbl a beep end") 'a))))

(test-group "endless loop"
  (define c (calc-run (with "lbl a 0 lbl 01 1 + gto 01 end") 'a))
  (test "still running" #t (calc-running? c))
  (test "RUNNING" (calc-display c))
  (test "other keys do nothing" #t (calc-running? (press c #\5 'sin)))
  (test "R/S stops it" #f (calc-running? (press c 'r/s)))
  (test "R/S goes on" #t (calc-running? (press c 'r/s 'r/s))))

(test-group "errors"
  (define c (press-line (with "lbl a 1 0 / 5 end") "a"))
  (test "DATA ERROR" (calc-display c))
  (test "it stopped" #f (calc-running? c))
  (test "at the line to blame" "04 /"
        (calc-display (press c 'back 'prgm))))

(test-group "writing one with keys"
  (define c (press plain-calc 'prgm 'lbl 'alpha "DBL" 'alpha #\2 '*))
  (test "00 NEW PROGRAM" (calc-display (press plain-calc 'prgm)))
  (test "03 *" (calc-display c))
  (test "02 2" (calc-line-text c -1))
  (test "01 LBL DBL" (calc-line-text c -2))
  (test "no line there" "" (calc-line-text c -4))
  (test "nothing was calculated" "0" (calc-display (press c 'prgm)))
  (test "it runs" "14"
        (calc-display (press c 'prgm #\7 'xeq 'alpha "DBL" 'alpha)))
  (test "while typing" "04 1.5_" (calc-display (press c #\1 #\. #\5)))
  (test "exponent" "04 -1.5E-3"
        (calc-display (press c #\1 #\. #\5 'chs 'eex #\3 'chs 'enter 'back)))
  (test "back in a number" "04 1_" (calc-display (press c #\1 #\2 'back)))
  (test "back deletes a line" "02 2" (calc-display (press c 'back)))
  (test "STO" "04 STO 05" (calc-display (press c 'sto #\0 #\5)))
  (test "STO + . Y" "04 ST+ Y" (calc-display (press c 'sto '+ #\. 'y)))
  (test "FIX" "04 FIX 2" (calc-display (press c 'fix #\2)))
  (test "text" "04 \"Hi 5\"" (calc-display (press c 'alpha "Hi 5" 'alpha)))
  (test "text leaves ALPHA alone" ""
        (machine-alpha (calc-machine (press c 'alpha "Hi" 'alpha))))
  (test "XEQ of a built-in" "04 SIN"
        (calc-display (press c 'xeq 'alpha "SIN" 'alpha)))
  (test "SST goes round" "00 TOP" (calc-display (press c 'sst 'sst)))
  (test "END" "04 END" (calc-display (press c 'sst)))
  (test "BST" "02 2" (calc-display (press c 'bst)))
  (test "a new line goes in the middle" "02 1/X"
        (calc-display (press c 'bst 'bst '1/x)))
  (test "GTO . 001" "01 LBL DBL" (calc-display (press c 'gto #\. "001")))
  (test "GTO ._ _ _" "GTO .0__" (calc-display (press c 'gto #\. #\0)))
  (test "GTO . . starts another" "00 NEW PROGRAM"
        (calc-display (press c 'gto #\. #\.)))
  (test "name in use" "NAME IS IN USE"
        (calc-display (press c 'gto #\. #\. 'lbl 'alpha "DBL" 'alpha)))
  (test "name in the middle" "NAME GOES ON LINE 1"
        (calc-display (press c 'lbl 'alpha "X" 'alpha)))
  (test "built-in name" "NAME IS BUILT IN"
        (calc-display (press plain-calc 'prgm 'lbl 'alpha "SIN" 'alpha)))
  (test "CLP" "NONEXISTENT"
        (calc-display
         (press c 'prgm 'xeq 'alpha "CLP" 'alpha 'alpha "DBL" 'alpha
                'xeq 'alpha "DBL" 'alpha))))

(test-group "SST one step at a time"
  (define c (press (with "lbl a 2 3 + end") 'gto 'alpha "A" 'alpha))
  (test "2" (calc-display (press c 'sst 'sst)))
  (test "3" (calc-display (press c 'sst 'sst 'sst)))
  (test "5" (calc-display (press c 'sst 'sst 'sst 'sst)))
  (test "stays stopped" #f (calc-running? (press c 'sst 'sst))))

(test-group "as text"
  (define c (with "lbl a 1.5e-3 \"Hi # there\" sto 5 sto + y fix 2 x<=y?
                   gto 1 b rtn lbl 1 end lbl b pse r/s end"))
  (test "programs-text"
        "lbl a\n  1.5e-3\n  \"Hi # there\"\n  sto 05\n  st+ y\n  fix 2\n  x<=y?\n  gto 01\n  xeq b\n  rtn\n  lbl 01\nend\n\nlbl b\n  pse\n  stop\nend\n\n"
        (calc-programs-text c))
  (test "save and load" (calc-programs-text c)
        (dynamic-wind
         (lambda () #f)
         (lambda ()
           (save-programs c "test-scratch.txt")
           (save-programs c "test-scratch.txt")
           (calc-programs-text
            (load-functions new-calc "test-scratch.txt")))
         (lambda () (delete-file "test-scratch.txt"))))
  (test "won't replace your own file"
        "there is already a file that save did not make"
        (guard (e ((error-object? e) (error->string e)))
          (save-programs c "examples/functions.txt")))
  (test "list" '("lbl b" "pse" "stop" "end") (calc-program-lines c 'b))
  (test "loading again replaces" "2"
        (calc-display
         (press-line (calc-add-programs (with "lbl a 1 end lbl b a end")
                                        (split-words "lbl a 2 end"))
                     "b"))))

(test-exit)
