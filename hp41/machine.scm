;;;; hp41/machine.scm -- everything the calculator remembers
;;;; hp41c-scheme v1.1.0 -- made by Claude AI
;;;
;;; The stack, 100 storage registers, 56 flags and the display format.
;;; Every function on the calculator takes one machine and returns the
;;; next.  Like the stack, a machine never changes.

(define-library (hp41 machine)

  (export new-machine machine?
          machine-stack with-stack on-stack
          machine-ref machine-store clear-registers
          register-count flag-count
          machine-flag? set-flag
          machine-style machine-digits with-format
          machine-notice with-notice
          machine-alpha with-alpha
          machine-beep? with-beep
          show-number show-typed)

  (import (scheme base)
          (hp41 number)
          (hp41 stack)
          (hp41 display))

  (begin

    (define-record-type machine
      (make-machine stack registers flags style digits notice alpha
                    beep?)
      machine?
      (stack     machine-stack)
      (registers machine-registers)     ; a vector of 100 numbers
      (flags     machine-flags)         ; a vector of 56 booleans
      (style     machine-style)         ; fix, sci, eng or all
      (digits    machine-digits)        ; the 4 in FIX 4
      (notice    machine-notice)        ; text to show instead of X, or #f
      (alpha     machine-alpha)         ; the ALPHA register, up to 24 letters
      (beep?     machine-beep?))        ; should somebody make a noise?

    (define zero (exact->hp 0))

    (define register-count 100)
    (define flag-count 56)

    ;; A copy of a vector with one place changed.
    (define (vector-with v index value)
      (let ((new (vector-copy v)))
        (vector-set! new index value)
        new))

    ;; Like the real one, start in FIX 4 with flags 28 and 29 set, which
    ;; gives 1,234.5000.
    (define new-machine
      (make-machine empty-stack
                    (make-vector register-count zero)
                    (vector-with (vector-with (make-vector flag-count #f)
                                              28 #t)
                                 29 #t)
                    'fix 4 #f "" #f))

    ;;; --- Changing one part -------------------------------------------

    (define (with-stack m stack)
      (make-machine stack (machine-registers m) (machine-flags m)
                    (machine-style m) (machine-digits m) (machine-notice m)
                    (machine-alpha m) (machine-beep? m)))

    (define (with-registers m registers)
      (make-machine (machine-stack m) registers (machine-flags m)
                    (machine-style m) (machine-digits m) (machine-notice m)
                    (machine-alpha m) (machine-beep? m)))

    (define (with-flags m flags)
      (make-machine (machine-stack m) (machine-registers m) flags
                    (machine-style m) (machine-digits m) (machine-notice m)
                    (machine-alpha m) (machine-beep? m)))

    (define (with-format m style digits)
      (make-machine (machine-stack m) (machine-registers m) (machine-flags m)
                    style digits (machine-notice m) (machine-alpha m)
                    (machine-beep? m)))

    (define (with-notice m notice)
      (make-machine (machine-stack m) (machine-registers m) (machine-flags m)
                    (machine-style m) (machine-digits m) notice
                    (machine-alpha m) (machine-beep? m)))

    ;; The ALPHA register keeps the last 24 characters.
    (define (with-alpha m text)
      (let ((extra (max 0 (- (string-length text) 24))))
        (make-machine (machine-stack m) (machine-registers m)
                      (machine-flags m) (machine-style m) (machine-digits m)
                      (machine-notice m)
                      (substring text extra (string-length text))
                      (machine-beep? m))))

    (define (with-beep m on?)
      (make-machine (machine-stack m) (machine-registers m)
                    (machine-flags m) (machine-style m) (machine-digits m)
                    (machine-notice m) (machine-alpha m) on?))

    ;; Turn a function on stacks into a function on machines.  Most of
    ;; the calculator's functions only care about the stack.
    (define (on-stack function)
      (lambda (m) (with-stack m (function (machine-stack m)))))

    ;;; --- Registers ---------------------------------------------------

    ;; A place is a register number, or one of the letters x y z t l for
    ;; the stack and LASTx.
    (define (machine-ref m place)
      (if (symbol? place)
          (stack-ref (machine-stack m) place)
          (vector-ref (machine-registers m) place)))

    (define (machine-store m place number)
      (if (symbol? place)
          (with-stack m (stack-store (machine-stack m) place number))
          (with-registers m (vector-with (machine-registers m)
                                         place number))))

    (define (clear-registers m)
      (with-registers m (make-vector register-count zero)))

    ;;; --- Flags -------------------------------------------------------

    (define (machine-flag? m number)
      (vector-ref (machine-flags m) number))

    (define (set-flag m number on?)
      (with-flags m (vector-with (machine-flags m) number on?)))

    ;;; --- Showing numbers ---------------------------------------------

    ;; A number in the current format.
    (define (show-number m x)
      (show-typed m (hp->display x (machine-style m) (machine-digits m))))

    ;; Text being typed keeps its digits and just gets its commas.
    (define (show-typed m text)
      (punctuate text (machine-flag? m 29) (machine-flag? m 28)))))
