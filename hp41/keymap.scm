;;;; hp41/keymap.scm -- the buttons, and what the PC keyboard does
;;;; hp41c-scheme v0.8.0 -- made by Claude AI
;;;
;;; Nothing here but data and a lookup, so it can be tested without a
;;; window.  Change these tables to rearrange the calculator.

(define-library (hp41 keymap)

  (export button-rows
          button-label button-key button-width button-style
          button-text button-letter key-note
          keyname->key keyname->letter keyname->char)

  (import (scheme base)
          (scheme char))

  (begin

    ;; Each button is
    ;;
    ;;     (width style  label key  shifted-label shifted-key
    ;;      letter shifted-letter)
    ;;
    ;; The functions and letters sit where an HP-41C owner's fingers
    ;; expect them.  The letters are for ALPHA mode; #f means none.
    ;;
    ;; Every key on the pad is different, because ASN remembers a key by
    ;; its name.  Every row is 20 units wide, so that rows of five
    ;; buttons and rows of four line up at both edges.
    (define button-rows
      '(((7 mode     "USER"  user      "" user     #f #f)
         (6 mode     "PRGM"  prgm      "" prgm     #f #f)
         (7 mode     "ALPHA" alpha     "" alpha    #f #f))
        ((4 function "Σ+"   s+         "Σ−"    s-    #\A #\a)
         (4 function "1/x"  1/x        "yˣ"    y^x   #\B #\^)
         (4 function "√x"   sqrt       "x²"    x^2   #\C #\=)
         (4 function "LOG"  log        "10ˣ"   10^x  #\D #\<)
         (4 function "LN"   ln         "eˣ"    e^x   #\E #\>))
        ((4 function "x⇄y"  x<>y       "CLΣ"   cls   #\F #f)
         (4 function "R↓"   rdn        "%"     %     #\G #\%)
         (4 function "SIN"  sin        "SIN⁻¹" asin  #\H #f)
         (4 function "COS"  cos        "COS⁻¹" acos  #\I #f)
         (4 function "TAN"  tan        "TAN⁻¹" atan  #\J #f))
        ((4 shift    "SHIFT" shift     "" shift      #f  #f)
         (4 function "XEQ"  xeq        "ASN"   asn   #\K #f)
         (4 function "STO"  sto        "LBL"   lbl   #\L #f)
         (4 function "RCL"  rcl        "GTO"   gto   #\M #f)
         (4 function "SST"  sst        "BST"   bst   #f  #f))
        ((8 enter    "ENTER ↑" enter   "CATALOG" catalog #\N #f)
         (4 function "CHS"  chs        "ISG"   isg   #\O #f)
         (4 function "EEX"  eex        "RTN"   rtn   #\P #f)
         (4 function "←"    back       "CLx"   clx   #f  #f))
        ((5 operator "−"    -          "x=y?"  x=y?  #\Q #\-)
         (5 digit    "7"    #\7        "SF"    sf    #\R #\7)
         (5 digit    "8"    #\8        "CF"    cf    #\S #\8)
         (5 digit    "9"    #\9        "FS?"   fs?   #\T #\9))
        ((5 operator "+"    +          "x≤y?"  x<=y? #\U #\+)
         (5 digit    "4"    #\4        "BEEP"  beep  #\V #\4)
         (5 digit    "5"    #\5        "P→R"   p-r   #\W #\5)
         (5 digit    "6"    #\6        "R→P"   r-p   #\X #\6))
        ((5 operator "×"    *          "x>y?"  x>y?  #\Y #\*)
         (5 digit    "1"    #\1        "FIX"   fix   #\Z #\1)
         (5 digit    "2"    #\2        "SCI"   sci   #\= #\2)
         (5 digit    "3"    #\3        "ENG"   eng   #\? #\3))
        ((5 operator "÷"    /          "x=0?"  x=0?  #\: #\/)
         (5 digit    "0"    #\0        "π"     pi    #\space #\0)
         (5 digit    "."    #\.        "LASTx" lastx #\, #\.)
         (5 function "R/S"  r/s        "VIEW"  view  #f  #f))))

    ;; Keys that do nothing yet.  They are greyed out, unless you put a
    ;; function of your own on them.
    (define programs "Coming in step 0.9, programs")
    (define later
      '(prgm lbl gto sst bst isg rtn x=y? x<=y? x>y? x=0? beep r/s))

    ;; Why a key does nothing, or #f if it works.
    (define (key-note key)
      (and (memv key later) programs))

    (define button-width car)
    (define button-style cadr)

    ;; The label or the key, with or without SHIFT.
    (define (button-label button shifted?)
      (list-ref button (if shifted? 4 2)))
    (define (button-key button shifted?)
      (list-ref button (if shifted? 5 3)))

    ;; The character this button types in ALPHA mode, or #f.
    (define (button-text button shifted?)
      (list-ref button (if shifted? 7 6)))

    ;; After STO and ".", the letters X Y Z T and L stand for the stack
    ;; and LASTx.  Returns the letter as a symbol, or #f.
    (define (button-letter button)
      (let ((found (assv (button-text button #f)
                         '((#\X . x) (#\Y . y) (#\Z . z)
                           (#\T . t) (#\L . l)))))
        (and found (cdr found))))

    ;; The same letters on the PC keyboard.
    (define (keyname->letter name)
      (let ((found (assoc (string-downcase name)
                          '(("x" . x) ("y" . y) ("z" . z)
                            ("t" . t) ("l" . l)))))
        (and found (cdr found))))

    ;; GTK's names for keys on the PC keyboard.
    (define key-names
      '(("Return" . enter)     ("KP_Enter" . enter)
        ("BackSpace" . back)   ("Delete" . clx)
        ("plus" . +)           ("KP_Add" . +)
        ("minus" . -)          ("KP_Subtract" . -)
        ("asterisk" . *)       ("KP_Multiply" . *)
        ("slash" . /)          ("KP_Divide" . /)
        ("period" . #\.)       ("KP_Decimal" . #\.)
        ("comma" . #\.)        ("KP_Separator" . #\.)
        ("e" . eex)            ("n" . chs)
        ("x" . x<>y)           ("l" . lastx)
        ("Down" . rdn)         ("Up" . r^)
        ("s" . shift)          ("p" . pi)
        ("m" . sto)            ("r" . rcl)
        ("a" . alpha)          ("u" . user)
        ("q" . xeq)))

    ;; Characters whose GTK name is a word.
    (define character-names
      '(("space" . #\space)     ("period" . #\.)    ("comma" . #\,)
        ("plus" . #\+)          ("minus" . #\-)     ("asterisk" . #\*)
        ("slash" . #\/)         ("equal" . #\=)     ("question" . #\?)
        ("colon" . #\:)         ("less" . #\<)      ("greater" . #\>)
        ("percent" . #\%)       ("asciicircum" . #\^)
        ("KP_Add" . #\+)        ("KP_Subtract" . #\-)
        ("KP_Multiply" . #\*)   ("KP_Divide" . #\/)
        ("KP_Decimal" . #\.)))

    ;; The character a PC key types in ALPHA mode, or #f.  Letters are
    ;; capitals, as on the calculator.
    (define (keyname->char name)
      (cond ((assoc name character-names) => cdr)
            ((digit-name->key name))
            ((and (= (string-length name) 1)
                  (char<=? #\a (char-downcase (string-ref name 0)) #\z))
             (char-upcase (string-ref name 0)))
            (else #f)))

    ;; "7" or "KP_7" -> #\7
    (define (digit-name->key name)
      (let* ((size (string-length name))
             (last (and (> size 0) (string-ref name (- size 1)))))
        (and last
             (char<=? #\0 last #\9)
             (or (= size 1)
                 (string=? (substring name 0 (- size 1)) "KP_"))
             last)))

    ;; The calculator key for a PC key, or #f if it does nothing.
    (define (keyname->key name)
      (or (digit-name->key name)
          (let ((found (or (assoc name key-names)
                           (assoc (string-downcase name) key-names))))
            (and found (cdr found)))))))
