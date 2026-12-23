;;;; hp41/entry.scm -- a number while you are typing it
;;;; hp41c-scheme v1.0.0 -- made by Claude AI

(define-library (hp41 entry)

  (export blank-entry entry->string entry->text entry->hp entry->hp-so-far
          type-digit type-point type-eex type-chs type-back
          add-char drop-last)

  (import (scheme base)
          (hp41 number))

  (begin

    ;;; --- A number being typed ----------------------------------------

    ;; We keep the text exactly as typed, because "1.50" and "1.5" are
    ;; the same number but must look different while you type.
    (define-record-type entry
      (make-entry minus? mantissa exponent-minus? exponent)
      entry?
      (minus?          entry-minus?)
      (mantissa        entry-mantissa)          ; "12.5"
      (exponent-minus? entry-exponent-minus?)
      (exponent        entry-exponent))         ; "3", or #f before EEX

    (define blank-entry (make-entry #f "" #f #f))

    (define (with-mantissa e text)
      (make-entry (entry-minus? e) text
                  (entry-exponent-minus? e) (entry-exponent e)))

    (define (with-exponent e text)
      (make-entry (entry-minus? e) (entry-mantissa e)
                  (and text (entry-exponent-minus? e)) text))

    (define (entry->string e)
      (string-append (if (entry-minus? e) "-" "")
                     (entry-mantissa e)
                     (if (entry-exponent e) " E" "")
                     (if (entry-exponent-minus? e) "-" "")
                     (or (entry-exponent e) "")))

    ;; The same number as one word, for a program: "-1.5e-3".
    (define (entry->text e)
      (if (zero? (digit-count (entry-mantissa e)))
          "0"
          (string-append (if (entry-minus? e) "-" "")
                         (entry-mantissa e)
                         (if (member (entry-exponent e) '(#f ""))
                             ""
                             (string-append
                              "e"
                              (if (entry-exponent-minus? e) "-" "")
                              (entry-exponent e))))))

    ;; The value so far.  Two things are legal to type but are not yet
    ;; numbers: a lone "." (call it zero) and an empty exponent, as in
    ;; "2 E" (call it E0).
    (define (entry->hp e)
      (string->hp (entry->text e)))

    ;; 9999 EEX 97 is out of range, but the next key may be CHS, which
    ;; makes it fine.  So X holds zero for now, and finish-entry reports
    ;; the problem if it is still there when typing ends.
    (define (entry->hp-so-far e)
      (guard (problem ((hp-error? problem) (exact->hp 0)))
        (entry->hp e)))

    ;;; --- Typing: the state machine -----------------------------------

    ;; Each of these takes the entry so far and returns the next one.
    ;; Which part a key changes depends on the state: an entry whose
    ;; exponent is #f is still in its mantissa.

    (define (digit-count text)
      (string-length (string-without-point text)))

    (define (string-without-point text)
      (let loop ((chars (string->list text)) (kept '()))
        (cond ((null? chars) (list->string (reverse kept)))
              ((char=? (car chars) #\.) (loop (cdr chars) kept))
              (else (loop (cdr chars) (cons (car chars) kept))))))

    (define (has-point? text)
      (< (digit-count text) (string-length text)))

    (define (add-char text c)
      (string-append text (string c)))

    ;; Ten digits in the mantissa, two in the exponent.  Extra digits
    ;; are ignored.
    (define (type-digit e c)
      (let ((exponent (entry-exponent e))
            (mantissa (entry-mantissa e)))
        (cond ((and exponent (< (string-length exponent) 2))
               (with-exponent e (add-char exponent c)))
              (exponent e)
              ((< (digit-count mantissa) 10)
               (with-mantissa e (add-char mantissa c)))
              (else e))))

    (define (type-point e)
      (if (or (entry-exponent e) (has-point? (entry-mantissa e)))
          e
          (with-mantissa e (add-char (entry-mantissa e) #\.))))

    ;; EEX with nothing typed yet means 1 EEX.
    (define (type-eex e)
      (cond ((entry-exponent e) e)
            ((string=? (entry-mantissa e) "")
             (with-exponent (with-mantissa e "1") ""))
            (else (with-exponent e ""))))

    (define (type-chs e)
      (if (entry-exponent e)
          (make-entry (entry-minus? e) (entry-mantissa e)
                      (not (entry-exponent-minus? e)) (entry-exponent e))
          (make-entry (not (entry-minus? e)) (entry-mantissa e) #f #f)))

    (define (drop-last text)
      (substring text 0 (- (string-length text) 1)))

    ;; Returns #f when there is nothing left.
    (define (type-back e)
      (let ((exponent (entry-exponent e))
            (mantissa (entry-mantissa e)))
        (cond ((not exponent)
               (and (> (string-length mantissa) 1)
                    (with-mantissa e (drop-last mantissa))))
              ((string=? exponent "") (with-exponent e #f))
              (else (with-exponent e (drop-last exponent))))))))
