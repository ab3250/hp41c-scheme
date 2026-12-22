;;;; hp41/keymap.scm -- the buttons, and what the PC keyboard does
;;;; hp41c-scheme v0.7.0 -- made by Claude AI
;;;
;;; Nothing here but data and a lookup, so it can be tested without a
;;; window.  Change these tables to rearrange the calculator.

(define-library (hp41 keymap)

  (export button-rows
          button-label button-key button-width button-style
          keyname->key
          button-letter keyname->letter)

  (import (scheme base)
          (scheme char))

  (begin

    ;; Each button is
    ;;
    ;;     (width style  label key  shifted-label shifted-key)
    ;;
    ;; The functions sit where an HP-41C owner's fingers expect them.
    ;; A key that is a string is not built yet: the string says when it
    ;; will be, and the button is greyed out until then.
    ;;
    ;; Every row is 20 units wide, so that rows of five buttons and rows
    ;; of four line up at both edges.
    (define programs  "Coming in step 0.9, programs")
    (define names     "Coming in step 0.8, USER and ALPHA")

    (define button-rows
      `(((4 function "Σ+"   s+         "Σ−"    s-)
         (4 function "1/x"  1/x        "yˣ"    y^x)
         (4 function "√x"   sqrt       "x²"    x^2)
         (4 function "LOG"  log        "10ˣ"   10^x)
         (4 function "LN"   ln         "eˣ"    e^x))
        ((4 function "x⇄y"  x<>y       "CLΣ"   cls)
         (4 function "R↓"   rdn        "%"     %)
         (4 function "SIN"  sin        "SIN⁻¹" asin)
         (4 function "COS"  cos        "COS⁻¹" acos)
         (4 function "TAN"  tan        "TAN⁻¹" atan))
        ((4 shift    "SHIFT" shift     "SHIFT" shift)
         (4 function "XEQ"  ,names     "ASN"   ,names)
         (4 function "STO"  sto        "LBL"   ,programs)
         (4 function "RCL"  rcl        "GTO"   ,programs)
         (4 function "SST"  ,programs  "BST"   ,programs))
        ((8 enter    "ENTER ↑" enter   "CATALOG" ,names)
         (4 function "CHS"  chs        "ISG"   ,programs)
         (4 function "EEX"  eex        "RTN"   ,programs)
         (4 function "←"    back       "CLx"   clx))
        ((5 operator "−"    -          "x=y?"  ,programs)
         (5 digit    "7"    #\7        "SF"    sf)
         (5 digit    "8"    #\8        "CF"    cf)
         (5 digit    "9"    #\9        "FS?"   fs?))
        ((5 operator "+"    +          "x≤y?"  ,programs)
         (5 digit    "4"    #\4        "BEEP"  ,programs)
         (5 digit    "5"    #\5        "P→R"   p-r)
         (5 digit    "6"    #\6        "R→P"   r-p))
        ((5 operator "×"    *          "x>y?"  ,programs)
         (5 digit    "1"    #\1        "FIX"   fix)
         (5 digit    "2"    #\2        "SCI"   sci)
         (5 digit    "3"    #\3        "ENG"   eng))
        ((5 operator "÷"    /          "x=0?"  ,programs)
         (5 digit    "0"    #\0        "π"     pi)
         (5 digit    "."    #\.        "LASTx" lastx)
         (5 function "R/S"  ,programs  "VIEW"  view))))

    (define button-width car)
    (define button-style cadr)

    ;; The label or the key, with or without SHIFT.
    (define (button-label button shifted?)
      (list-ref button (if shifted? 4 2)))
    (define (button-key button shifted?)
      (list-ref button (if shifted? 5 3)))

    ;; After STO and ".", five buttons stand for the stack and LASTx.
    ;; They are the ones with these letters on an HP-41C.  Returns the
    ;; letter as a symbol, or #f.
    (define (button-letter button)
      (let ((found (assv (button-key button #f)
                         '((#\9 . t) (#\6 . x) (* . y) (#\1 . z) (sto . l)))))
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
        ("m" . sto)            ("r" . rcl)))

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
