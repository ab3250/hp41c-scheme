;;;; hp41/display.scm -- numbers as people like to read them
;;;; hp41c-scheme v0.9.0 -- made by Claude AI
;;;
;;; The display never changes a number.  It only decides how many of
;;; its ten digits to show.

(define-library (hp41 display)

  (export hp->display punctuate)

  (import (scheme base)
          (hp41 number))

  (begin

    ;; style is fix, sci, eng or all.  digits is the 4 in FIX 4, and is
    ;; ignored for all.
    (define (hp->display x style digits)
      (string-append
       (if (negative? (hp-mantissa x)) "-" "")
       (case style
         ((fix) (show-fix x digits))
         ((sci) (show-sci x digits))
         ((eng) (show-eng x digits))
         (else  (show-all x)))))

    ;;; --- Helpers -----------------------------------------------------

    (define (round-half-up q)
      (floor (+ q 1/2)))

    ;; Pad with zeros in front: "7" 3 -> "007"
    (define (pad-left text size)
      (string-append (make-string (max 0 (- size (string-length text))) #\0)
                     text))

    ;; Put a point after the first `places` digits, adding zeros if the
    ;; digits run out: "15" 3 -> "150", "125" 1 -> "1.25"
    (define (insert-point text places)
      (let ((size (string-length text)))
        (if (<= size places)
            (string-append text (make-string (- places size) #\0))
            (string-append (substring text 0 places)
                           "."
                           (substring text places size)))))

    (define (with-exponent text exponent)
      (string-append text " E" (number->string exponent)))

    ;; Round to `count` digits.  Calls receive with the digits as text
    ;; and the exponent, which goes up by one when 9.99 becomes 10.0.
    (define (call-with-rounded x count receive)
      (let ((m (round-half-up (/ (abs (hp-mantissa x))
                                 (expt 10 (- 10 count))))))
        (if (= m (expt 10 count))
            (receive (number->string (quotient m 10)) (+ (hp-exponent x) 1))
            (receive (pad-left (number->string m) count) (hp-exponent x)))))

    ;;; --- FIX, SCI and ENG --------------------------------------------

    ;; Ten digits at most, so a big number shows fewer decimals.
    ;; Numbers too big for that, or so small that only zeros would show,
    ;; switch to SCI.
    (define (show-fix x digits)
      (let* ((exponent (hp-exponent x))
             (decimals (if (negative? exponent)
                           digits
                           (min digits (- 9 exponent)))))
        (if (> exponent 9)
            (show-sci x digits)
            (let ((scaled (round-half-up
                           (* (abs (hp->exact x)) (expt 10 decimals)))))
              (if (and (zero? scaled) (not (hp-zero? x)))
                  (show-sci x digits)
                  (let ((text (pad-left (number->string scaled)
                                        (+ decimals 1))))
                    (if (zero? decimals)
                        (string-append text ".")
                        (insert-point text
                                      (- (string-length text)
                                         decimals)))))))))

    (define (show-sci x digits)
      (call-with-rounded x (+ digits 1)
        (lambda (text exponent)
          (with-exponent (insert-point text 1) exponent))))

    ;; Like SCI, but the exponent is a multiple of three.
    (define (show-eng x digits)
      (call-with-rounded x (+ digits 1)
        (lambda (text exponent)
          (let ((extra (modulo exponent 3)))
            (with-exponent (insert-point text (+ extra 1))
                           (- exponent extra))))))

    ;;; --- ALL ---------------------------------------------------------

    ;; Every digit that matters.  The real calculator doesn't have this
    ;; one, but it is handy.

    ;; "1500000000" -> "15"
    (define (drop-trailing-zeros text)
      (let ((last (- (string-length text) 1)))
        (if (and (> last 0) (char=? (string-ref text last) #\0))
            (drop-trailing-zeros (substring text 0 last))
            text)))

    (define (show-all x)
      (let* ((text     (drop-trailing-zeros
                        (number->string (abs (hp-mantissa x)))))
             (exponent (hp-exponent x))
             (zeros    (- (- exponent) 1)))     ; zeros after "0."
        (cond ((hp-zero? x) "0")
              ;; 12.5
              ((<= 0 exponent 9)
               (insert-point text (+ exponent 1)))
              ;; 0.00125, if that fits in ten places
              ((and (negative? exponent)
                    (<= (+ zeros (string-length text)) 10))
               (string-append "0." (make-string zeros #\0) text))
              ;; 1.25 E-20
              (else
               (with-exponent (insert-point text 1) exponent)))))

    ;;; --- Commas and points -------------------------------------------

    ;; Finish a number's text the way flags 28 and 29 ask.
    ;;   commas? (flag 29): 1234567. -> 1,234,567.
    ;;   point?  (flag 28): if off, swap them: 1.234.567,
    ;; Without commas, a point with nothing after it is dropped too.
    (define (punctuate text commas? point?)
      (let* ((digits-start (if (and (positive? (string-length text))
                                    (char=? (string-ref text 0) #\-))
                               1 0))
             (digits-end   (skip-digits text digits-start))
             (after        (substring text digits-end (string-length text)))
             (whole        (substring text digits-start digits-end))
             (result
              (string-append
               (substring text 0 digits-start)
               (if commas? (group-by-threes whole) whole)
               (if (and (not commas?) (string=? after ".")) "" after))))
        (if point? result (string-map swap-mark result))))

    (define (skip-digits text i)
      (if (and (< i (string-length text))
               (char<=? #\0 (string-ref text i) #\9))
          (skip-digits text (+ i 1))
          i))

    (define (group-by-threes digits)
      (let ((size (string-length digits)))
        (if (<= size 3)
            digits
            (string-append (group-by-threes (substring digits 0 (- size 3)))
                           ","
                           (substring digits (- size 3) size)))))

    (define (swap-mark c)
      (case c
        ((#\.) #\,)
        ((#\,) #\.)
        (else c)))))
