(define-library (hascheme base)
  (import (prefix (except (scheme base)
                          quote define-syntax syntax-rules
                          let-syntax letrec-syntax
                          let* letrec letrec* ... _)
                  r7rs:)
          (only (scheme base) define-syntax syntax-rules quote
                let* letrec letrec* ... _ let-syntax letrec-syntax)
          (hascheme implementation-support)
          (rename (hascheme prelude)
                  (hs:lambda lambda)
                  (hs:define define))
          (hascheme eager)
          (hascheme case-lambda))
  (export lambda define let let* letrec letrec* do
          if or and when unless cond case
          define-record-type
          quote
          seq
          ;; equivalent procedures
          eq? eqv? equal?
          ;; numbers
          = < > <= >=
          number? complex? real? rational? integer? exact? inexact?
          exact-integer? negative? positive? zero? odd? even?
          max min + - * / abs floor/ floor-quotient floor-remainder
          truncate/ truncate-quotient truncate-remainder quotient
          remainder modulo gcd lcm numerator denominator floor
          ceiling truncate round rationalize square exact-integer-sqrt
          expt inexact exact number->string string->number
          ;; booleans
          boolean? not boolean=?
          ;; pairs and lists
          car cdr null? pair? cons list
          caar cadr cdar cddr
          list? make-list length append reverse
          list-tail list-ref
          member memq memv
          assoc assq assv
          list-copy
          ;; symbols
          symbol? symbol=? symbol->string string->symbol
          ;; chars
          char? char->integer integer->char
          char=? char<? char<=? char>? char>=?
          ;; strings
          string? make-string string-length substring
          string-append string->list string-copy
          string=? string<=? string>? string>=? list->string
          ;; vectors
          vector? vector-length vector-ref vector->string string->vector
          vector-copy vector-append vector make-vector list->vector
          ;; bytevectors
          bytevector? make-bytevector bytevector bytevector-length
          bytevector-u8-ref
          bytevector-copy bytevector-append utf8->string string->utf8
          ;; control features
          procedure? string-map apply map
          ;; exceptions
          error error-object? error-object-message error-object-irritants
          read-error? file-error?
          vector-map
          ;; Ports
          eof-object eof-object?)
  (cond-expand
    ((not chicken) (export _ ... =>))
    (else))
  (include "base.scm"))