;;;; hp41/keystrokes.scm -- functions written as key presses
;;;; hp41c-scheme v0.5.0 -- made by Claude AI
;;;
;;; A text file holds functions like this:
;;;
;;;     lbl cube
;;;       enter enter * *
;;;     end
;;;
;;; Each one becomes a single procedure from stack to stack, just like
;;; the built-in functions.  Tests, jumps and loops come in a later step.

(define-library (hp41 keystrokes)

  (export add-keystroke-functions)

  (import (scheme base)
          (hp41 number)
          (hp41 stack)
          (hp41 words)
          (hp41 calc))

  (begin

    ;; Turn one word into a procedure from stack to stack.  Names are
    ;; looked up now, not when the function runs, so a spelling mistake
    ;; is found while loading.
    (define (word->step c word)
      (let ((function (calc-function c (word->name word))))
        (cond (function)
              ((number-word? word)
               (let ((number (string->hp word)))
                 (lambda (s) (stack-push s number))))
              (else (error "unknown word" word)))))

    ;; Join steps into one procedure that does them in order.
    (define (steps->function steps)
      (lambda (s)
        (let loop ((s s) (steps steps))
          (if (null? steps)
              s
              (loop ((car steps) s) (cdr steps))))))

    (define (add-one c name-word body)
      (when (number-word? name-word)
        (error "a number cannot be a name" name-word))
      (calc-add-function
       c
       (word->name name-word)
       (steps->function (map (lambda (word) (word->step c word)) body))))

    (define (word-is? word name)
      (eq? (word->name word) name))

    ;; Read "lbl NAME ... end" again and again until no words are left.
    ;; Each function can use the ones above it.
    (define (add-keystroke-functions c words)
      (cond ((null? words) c)
            ((not (word-is? (car words) 'lbl))
             (error "expected lbl but found" (car words)))
            ((null? (cdr words))
             (error "lbl needs a name"))
            (else
             (let ((name (cadr words)))
               (let loop ((words (cddr words)) (body '()))
                 (cond ((or (null? words) (word-is? (car words) 'lbl))
                        (error "missing end after lbl" name))
                       ((word-is? (car words) 'end)
                        (add-keystroke-functions
                         (add-one c name (reverse body))
                         (cdr words)))
                       (else
                        (loop (cdr words) (cons (car words) body)))))))))))
