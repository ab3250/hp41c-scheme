;;;; hp41/stack.scm -- the four-level RPN stack
;;;; hp41c-scheme v1.1.0 -- made by Claude AI
;;;
;;;     T   top
;;;     Z
;;;     Y
;;;     X   the one you see in the display
;;;
;;; Beside the stack sit LASTx, which remembers X from before the last
;;; calculation, and the "lift" flag, which decides what happens when
;;; the next number arrives.
;;;
;;; A stack never changes.  Every operation returns a new one, so if an
;;; operation fails, the caller still holds the old stack, untouched.

(define-library (hp41 stack)

  (export stack? empty-stack make-stack
          stack-x stack-y stack-z stack-t   ; look at the registers
          stack-last-x stack-lift?
          stack-push                        ; a number arrives
          stack-set-x                       ; ...and changes as you type
          stack-enter                       ; ENTER
          stack-clear-x stack-clear         ; CLX, CLST
          stack-swap                        ; X<>Y
          stack-roll-down stack-roll-up     ; RDN, R^
          stack-recall-last-x               ; LASTX
          stack-change-sign                 ; CHS
          stack-apply-1 stack-apply-2       ; 1/X and friends, + - * /
          stack-apply-pair                  ; P-R, R-P
          stack-show-count                  ; S+, S-
          stack-ref stack-store)            ; RCL Y, STO Y

  (import (scheme base)
          (scheme write)
          (hp41 number))

  (begin

    ;;; --- The record --------------------------------------------------

    (define-record-type stack
      (make-stack x y z t last-x lift?)
      stack?
      (x      stack-x)
      (y      stack-y)
      (z      stack-z)
      (t      stack-t)
      (last-x stack-last-x)
      (lift?  stack-lift?))

    (define zero (exact->hp 0))

    (define empty-stack
      (make-stack zero zero zero zero zero #f))

    ;; Most operations change the four levels, leave LASTx alone and
    ;; enable stack lift.  This helper covers them.
    (define (with-levels s x y z t)
      (make-stack x y z t (stack-last-x s) #t))

    ;;; --- A number arrives --------------------------------------------

    ;; Used for a number keyed in, and later for RCL.
    ;; Lift on:  everything moves up and the old T is lost.
    ;; Lift off: the number simply replaces X.
    (define (stack-push s number)
      (if (stack-lift? s)
          (with-levels s number (stack-x s) (stack-y s) (stack-z s))
          (with-levels s number (stack-y s) (stack-z s) (stack-t s))))

    ;; Replace X and nothing else.  Used while a number is being typed,
    ;; when each digit gives X a new value.
    (define (stack-set-x s number)
      (with-levels s number (stack-y s) (stack-z s) (stack-t s)))

    ;; ENTER copies X up into Y and turns lift off, so that the next
    ;; number replaces the copy left in X.
    (define (stack-enter s)
      (make-stack (stack-x s) (stack-x s) (stack-y s) (stack-z s)
                  (stack-last-x s)
                  #f))

    ;; CLX also turns lift off: the next number replaces the zero.
    (define (stack-clear-x s)
      (make-stack zero (stack-y s) (stack-z s) (stack-t s)
                  (stack-last-x s)
                  #f))

    ;;; --- Rearranging -------------------------------------------------

    ;; CLST clears the four levels.  LASTx is not one of them.
    (define (stack-clear s)
      (with-levels s zero zero zero zero))

    (define (stack-swap s)
      (with-levels s (stack-y s) (stack-x s) (stack-z s) (stack-t s)))

    ;; RDN: everything moves down one, and X goes round to T.
    (define (stack-roll-down s)
      (with-levels s (stack-y s) (stack-z s) (stack-t s) (stack-x s)))

    ;; R^: everything moves up one, and T comes round to X.
    (define (stack-roll-up s)
      (with-levels s (stack-t s) (stack-x s) (stack-y s) (stack-z s)))

    (define (stack-recall-last-x s)
      (stack-push s (stack-last-x s)))

    ;;; --- Calculating -------------------------------------------------

    ;; CHS is the odd one out: it changes X but does not save LASTx.
    (define (stack-change-sign s)
      (with-levels s
                   (hp-negate (stack-x s))
                   (stack-y s) (stack-z s) (stack-t s)))

    ;; One-number functions replace X.  The old X goes to LASTx.
    (define (stack-apply-1 s operation)
      (make-stack (operation (stack-x s))
                  (stack-y s) (stack-z s) (stack-t s)
                  (stack-x s)
                  #t))

    ;; Two-number functions use up Y and X, in that order, so that
    ;; 8 ENTER 5 - means 8 - 5.  The stack drops, and T is copied down
    ;; into Z rather than being replaced with zero.
    (define (stack-apply-2 s operation)
      (make-stack (operation (stack-y s) (stack-x s))
                  (stack-z s) (stack-t s) (stack-t s)
                  (stack-x s)
                  #t))

    ;; Replace both X and Y, and drop nothing.  Each procedure gets the
    ;; old x and the old y.
    (define (stack-apply-pair s new-x new-y)
      (make-stack (new-x (stack-x s) (stack-y s))
                  (new-y (stack-x s) (stack-y s))
                  (stack-z s) (stack-t s)
                  (stack-x s)
                  #t))

    ;; After S+, X shows how many points there are.  Lift is off, so the
    ;; next number replaces that count.
    (define (stack-show-count s count)
      (make-stack count (stack-y s) (stack-z s) (stack-t s)
                  (stack-x s)
                  #f))

    ;;; --- One level by its letter: x y z t, or l for LASTx ------------

    (define (stack-ref s letter)
      (case letter
        ((x) (stack-x s))
        ((y) (stack-y s))
        ((z) (stack-z s))
        ((t) (stack-t s))
        ((l) (stack-last-x s))
        (else (error "not a stack letter" letter))))

    (define (stack-store s letter number)
      (define (new this)
        (if (eq? this letter) number (stack-ref s this)))
      (make-stack (new 'x) (new 'y) (new 'z) (new 't) (new 'l) #t)))

  ;;; --- CHICKEN only: print readably in the REPL ----------------------

  (cond-expand
    (chicken
     (import (only (chicken base) record-printer))
     (begin
       (set! (record-printer stack)
         (lambda (s port)
           (define (show label value)
             (display label port)
             (display (hp->string value) port))
           (show "#<stack T:" (stack-t s))
           (show " Z:" (stack-z s))
           (show " Y:" (stack-y s))
           (show " X:" (stack-x s))
           (show " LASTx:" (stack-last-x s))
           (display (if (stack-lift? s) " lift>" " no-lift>") port)))))
    (else)))
