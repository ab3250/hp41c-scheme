;;;; hp41/number.scm -- HP-41C style decimal numbers
;;;; hp41c-scheme v0.4.0 -- made by Claude AI
;;;
;;; An HP-41C register holds a sign, a 10-digit decimal mantissa and
;;; a 2-digit exponent.  We store the same thing as two integers:
;;;
;;;     value = mantissa * 10^(exponent - 9)
;;;
;;; The mantissa carries the sign.  Its size is always exactly ten
;;; digits (1000000000 .. 9999999999), or it is 0 for zero.
;;; So 1.5 is mantissa 1500000000, exponent 0.

(define-library (hp41 number)

  (export hp? hp-mantissa hp-exponent     ; look inside a number
          exact->hp hp->exact             ; convert to and from Scheme numbers
          string->hp hp->string           ; convert to and from text
          hp+ hp- hp* hp/ hp-negate       ; arithmetic
          hp=? hp<? hp-zero?              ; comparison
          hp-error? hp-error-message fail) ; calculator errors

  (import (scheme base)                   ; most of the language
          (scheme char)                   ; char-ci=?
          (scheme write))                 ; display

  (begin

    ;;; --- The record --------------------------------------------------

    ;; make-hp is not exported.  Code outside this library can only get
    ;; a number through exact->hp or string->hp, so every hp is well
    ;; formed.
    (define-record-type hp
      (make-hp mantissa exponent)
      hp?
      (mantissa hp-mantissa)
      (exponent hp-exponent))

    (define digits 10)
    (define max-exponent 99)
    (define mantissa-limit (expt 10 digits))      ; first 11-digit integer

    ;;; --- Errors ------------------------------------------------------

    ;; R7RS lets us raise any object, so a calculator error is simply a
    ;; record holding the text the real display would show.
    (define-record-type hp-error
      (make-hp-error message)
      hp-error?
      (message hp-error-message))

    (define (fail message)
      (raise (make-hp-error message)))

    ;;; --- Scheme number -> hp -----------------------------------------

    ;; How many decimal digits does the positive integer n have?
    (define (digit-count n)
      (string-length (number->string n)))

    ;; Find e such that 10^e <= q < 10^(e+1), for an exact q > 0.
    ;; Digit counts give a guess that is right or one too high.
    (define (decimal-exponent q)
      (let ((guess (- (digit-count (numerator q))
                      (digit-count (denominator q)))))
        (if (< q (expt 10 guess))
            (- guess 1)
            guess)))

    ;; Round a positive exact number to an integer, halves going up.
    ;; (Scheme's own `round` sends halves to the even neighbour.)
    (define (round-half-up q)
      (floor (+ q 1/2)))

    ;; Build an hp, checking the exponent range.
    ;; Too big is an error.  Too small quietly becomes zero.
    (define (checked-hp negative? mantissa exponent)
      (cond ((> exponent max-exponent) (fail "OUT OF RANGE"))
            ((< exponent (- max-exponent)) (make-hp 0 0))
            (else (make-hp (if negative? (- mantissa) mantissa) exponent))))

    ;; The one place where rounding happens.
    (define (exact->hp q)
      (unless (and (rational? q) (exact? q))
        (error "exact->hp: expected an exact number" q))
      (if (zero? q)
          (make-hp 0 0)
          (let* ((size (abs q))
                 (e    (decimal-exponent size))
                 (m    (round-half-up (* size (expt 10 (- digits 1 e))))))
            ;; 9.99999999996 rounds up to eleven digits: shift it back.
            (if (= m mantissa-limit)
                (checked-hp (negative? q) (quotient m 10) (+ e 1))
                (checked-hp (negative? q) m e)))))

    ;;; --- hp -> Scheme number -----------------------------------------

    (define (hp->exact x)
      (* (hp-mantissa x)
         (expt 10 (- (hp-exponent x) (- digits 1)))))

    ;;; --- Arithmetic --------------------------------------------------

    ;; Every operation has the same shape: go to exact Scheme numbers,
    ;; do the sum with no error at all, then round once on the way back.
    (define (lift operation)
      (lambda (a b)
        (exact->hp (operation (hp->exact a) (hp->exact b)))))

    (define hp+ (lift +))
    (define hp- (lift -))
    (define hp* (lift *))

    (define (hp/ a b)
      (if (hp-zero? b)
          (fail "DATA ERROR")
          (exact->hp (/ (hp->exact a) (hp->exact b)))))

    ;; Flipping the sign never needs rounding, so build the result
    ;; directly.  Zero stays zero, because (- 0) is 0.
    (define (hp-negate x)
      (make-hp (- (hp-mantissa x)) (hp-exponent x)))

    ;;; --- Comparison --------------------------------------------------

    (define (hp-zero? x) (zero? (hp-mantissa x)))
    (define (hp=? a b) (= (hp->exact a) (hp->exact b)))
    (define (hp<? a b) (< (hp->exact a) (hp->exact b)))

    ;;; --- Text --------------------------------------------------------

    ;; Is text an optional sign, digits with at most one point, then an
    ;; optional exponent of one or two digits?
    ;;
    ;; Each helper takes a position and returns the position after
    ;; whatever it recognised, or the same position if it saw nothing.
    (define (number-syntax? text)
      (define end (string-length text))
      (define (at? i ok?)
        (and (< i end) (ok? (string-ref text i))))
      (define (skip-one i ok?)
        (if (at? i ok?) (+ i 1) i))
      (define (skip-digits i)
        (if (at? i ascii-digit?) (skip-digits (+ i 1)) i))
      (define (sign? c) (or (char=? c #\+) (char=? c #\-)))
      (define (point? c) (char=? c #\.))
      (define (e? c) (char-ci=? c #\e))
      (let* ((whole     (skip-one 0 sign?))
             (point     (skip-digits whole))
             (fraction  (skip-one point point?))
             (after     (skip-digits fraction))
             (any-digit? (or (< whole point) (< fraction after))))
        (and any-digit?
             (or (= after end)
                 (and (at? after e?)
                      (let* ((start (skip-one (+ after 1) sign?))
                             (stop  (skip-digits start)))
                        (and (= stop end)
                             (<= 1 (- stop start) 2))))))))

    ;; R7RS char-numeric? also accepts digits from other scripts.
    (define (ascii-digit? c)
      (char<=? #\0 c #\9))

    ;; Return an hp, or #f if the text is not a number (like
    ;; string->number).
    (define (string->hp text)
      (and (number-syntax? text)
           ;; "#e" asks Scheme to read the decimal exactly, not as a float.
           (exact->hp (string->number (string-append "#e" text)))))

    ;; Every digit, for debugging.  FIX, SCI and ENG come in a later step.
    (define (hp->string x)
      (let ((text (number->string (abs (hp-mantissa x)))))
        (if (hp-zero? x)
            "0.000000000e0"
            (string-append (if (negative? (hp-mantissa x)) "-" "")
                           (substring text 0 1)
                           "."
                           (substring text 1 digits)
                           "e"
                           (number->string (hp-exponent x)))))))

  ;;; --- CHICKEN only --------------------------------------------------

  ;; R7RS has no way to say how a record prints.  CHICKEN does, so use
  ;; it when we can.  Other Schemes skip this part.
  (cond-expand
    (chicken
     (import (only (chicken base) record-printer))
     (begin
       (define (print-as name text-of)
         (lambda (x port)
           (display "#<" port)
           (display name port)
           (display " " port)
           (display (text-of x) port)
           (display ">" port)))
       (set! (record-printer hp) (print-as "hp" hp->string))
       (set! (record-printer hp-error)
             (print-as "hp-error" hp-error-message))))
    (else)))
