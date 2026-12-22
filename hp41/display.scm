;;;; hp41/display.scm -- numbers as people like to read them
;;;; hp41c-scheme v0.5.0 -- made by Claude AI
;;;
;;; Shows every digit that matters and drops trailing zeros.  The real
;;; FIX, SCI and ENG formats will join this library in step 0.7.

(define-library (hp41 display)

  (export hp->display)

  (import (scheme base)
          (hp41 number))

  (begin

    ;; "1500000000" -> "15"
    (define (drop-trailing-zeros text)
      (let ((last (- (string-length text) 1)))
        (if (and (> last 0) (char=? (string-ref text last) #\0))
            (drop-trailing-zeros (substring text 0 last))
            text)))

    ;; Put a decimal point after the first `places` digits, padding with
    ;; zeros when the digits run out: "15" 3 -> "150", "125" 1 -> "1.25"
    (define (insert-point text places)
      (let ((size (string-length text)))
        (if (<= size places)
            (string-append text (make-string (- places size) #\0))
            (string-append (substring text 0 places)
                           "."
                           (substring text places size)))))

    (define (hp->display x)
      (let* ((text     (drop-trailing-zeros
                        (number->string (abs (hp-mantissa x)))))
             (exponent (hp-exponent x))
             (sign     (if (negative? (hp-mantissa x)) "-" ""))
             (zeros    (- (- exponent) 1)))     ; zeros after "0."
        (string-append
         sign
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
                (string-append (insert-point text 1)
                               " E" (number->string exponent)))))))))
