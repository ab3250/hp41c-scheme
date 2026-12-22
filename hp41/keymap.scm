;;;; hp41/keymap.scm -- the buttons, and what the PC keyboard does
;;;; hp41c-scheme v0.5.0 -- made by Claude AI
;;;
;;; Nothing here but data and a lookup, so it can be tested without a
;;; window.  Change these tables to rearrange the calculator.

(define-library (hp41 keymap)

  (export button-rows
          button-label button-key button-width button-style
          keyname->key)

  (import (scheme base)
          (scheme char))

  (begin

    ;; Each button is (label key width style).  Every row is four
    ;; columns wide.  Styles are the CSS classes in window.scm.
    (define button-rows
      '((("1/x"   1/x   1 function) ("x²"    x^2 1 function)
         ("LASTx" lastx 1 function) ("CLx"   clx 1 function))
        (("x⇄y"   x<>y  1 function) ("R↓"    rdn 1 function)
         ("R↑"    r^    1 function) ("CLST" clst 1 function))
        (("ENTER ↑" enter 2 enter)
         ("CHS"   chs   1 function) ("EEX"   eex 1 function))
        (("−" - 1 operator) ("7" #\7 1 digit) ("8" #\8 1 digit) ("9" #\9 1 digit))
        (("+" + 1 operator) ("4" #\4 1 digit) ("5" #\5 1 digit) ("6" #\6 1 digit))
        (("×" * 1 operator) ("1" #\1 1 digit) ("2" #\2 1 digit) ("3" #\3 1 digit))
        (("÷" / 1 operator) ("0" #\0 1 digit) ("." #\. 1 digit) ("←" back 1 digit))))

    (define button-label car)
    (define button-key cadr)
    (define (button-width button) (list-ref button 2))
    (define (button-style button) (list-ref button 3))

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
        ("Down" . rdn)         ("Up" . r^)))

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
