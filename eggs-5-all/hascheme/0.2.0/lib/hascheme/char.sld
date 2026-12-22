(define-library (hascheme char)
  (import (hascheme base) (hascheme eager)
          (prefix (scheme char) r7rs:))
  (export char-ci=? char-ci<? char-ci<=? char-ci>? char-ci>=?
          char-alphabetic? char-numeric? char-whitespace? char-upper-case?
          char-lower-case? digit-value char-upcase char-downcase char-foldcase
          string-ci=? string-ci<? string-ci<=? string-ci>? string-ci>=?
          string-upcase string-downcase string-foldcase)
  (begin
    (define-binary-wrapper
        (char-ci=? r7rs:char-ci=?)
      (char-ci<? r7rs:char-ci<?)
      (char-ci<=? r7rs:char-ci<=?)
      (char-ci>? r7rs:char-ci>?)
      (char-ci>=? r7rs:char-ci>=?)
      (string-ci=? r7rs:string-ci=?)
      (string-ci<? r7rs:string-ci<?)
      (string-ci<=? r7rs:string-ci<=?)
      (string-ci>? r7rs:string-ci>?)
      (string-ci>=? r7rs:string-ci>=?))
    (define-wrappers-from-strict
        ((char-alphabetic? x) r7rs:char-alphabetic?)
      ((char-numeric? x) r7rs:char-numeric?)
      ((char-whitespace? x) r7rs:char-whitespace?)
      ((char-upper-case? x) r7rs:char-upper-case?)
      ((char-lower-case? x) r7rs:char-lower-case?)
      ((digit-value x) r7rs:digit-value)
      ((char-upcase x) r7rs:char-upcase)
      ((char-downcase x) r7rs:char-downcase)
      ((char-foldcase x) r7rs:char-foldcase)
      ((string-upcase x) r7rs:string-upcase)
      ((string-downcase x) r7rs:string-downcase)
      ((string-foldcase x) r7rs:string-foldcase))))