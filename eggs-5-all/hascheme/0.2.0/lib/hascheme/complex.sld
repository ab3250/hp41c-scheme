(define-library (hascheme complex)
  (import (hascheme base) (hascheme eager)
          (prefix (scheme complex) r7rs:))
  (export make-rectangular make-polar real-part imag-part
          magnitude angle)
  (begin
    (define-wrappers-from-strict
        ;; Numbers
      ((make-rectangular x y) r7rs:make-rectangular)
      ((make-polar x y) r7rs:make-polar)
      ((real-part x) r7rs:real-part)
      ((imag-part x) r7rs:imag-part)
      ((magnitude x) r7rs:magnitude)
      ((angle x) r7rs:angle))))