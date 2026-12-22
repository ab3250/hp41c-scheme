;;;; hp41/keystrokes.scm -- functions written as key presses
;;;; hp41c-scheme v0.7.0 -- made by Claude AI
;;;
;;; A text file holds functions like this:
;;;
;;;     lbl cube
;;;       enter enter * *
;;;     end
;;;
;;; Each one becomes a single procedure from machine to machine, just like
;;; the built-in functions.  Tests, jumps and loops come in a later step.

(define-library (hp41 keystrokes)

  (export add-keystroke-functions)

  (import (scheme base)
          (hp41 number)
          (hp41 stack)
          (hp41 machine)
          (hp41 functions)
          (hp41 words)
          (hp41 calc))

  (begin

    ;; Turn a list of words into a list of procedures from machine to
    ;; machine.  Names are looked up now, not when the function runs, so
    ;; a spelling mistake is found while loading.
    (define (words->steps c words)
      (if (null? words)
          '()
          (let* ((word     (car words))
                 (rest     (cdr words))
                 (name     (word->name word))
                 (function (calc-function c name)))
            (cond (function
                   (cons function (words->steps c rest)))
                  ((find-asking name)
                   (asking->steps c name rest))
                  ((number-word? word)
                   (let ((number (string->hp word)))
                     (cons (on-stack (lambda (s) (stack-push s number)))
                           (words->steps c rest))))
                  (else (error "unknown word" word))))))

    ;; STO and friends use up the next word as well: sto 05, sto + 05.
    (define (asking->steps c name words)
      (if (null? words)
          (error "needs a number after it" name)
          (let ((combined (combine-names name (word->name (car words)))))
            (if combined
                (asking->steps c combined (cdr words))
                (let* ((asking (find-asking name))
                       (place  (argument-word->place
                                asking
                                (symbol->string
                                 (word->name (car words))))))
                  (unless place
                    (error "cannot use this word after" name (car words)))
                  (cons (lambda (m) (run-asking asking m place))
                        (words->steps c (cdr words))))))))

    ;; Join steps into one procedure that does them in order.
    (define (steps->function steps)
      (lambda (m)
        (let loop ((m m) (steps steps))
          (if (null? steps)
              m
              (loop ((car steps) m) (cdr steps))))))

    (define (add-one c name-word body)
      (when (number-word? name-word)
        (error "a number cannot be a name" name-word))
      (calc-add-function
       c
       (word->name name-word)
       (steps->function (words->steps c body))))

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
