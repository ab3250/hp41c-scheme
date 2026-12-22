;;;; hp41/loader.scm -- load functions from a file
;;;; hp41c-scheme v0.7.0 -- made by Claude AI

(define-library (hp41 loader)

  (export load-functions)

  (import (scheme base)
          (scheme file)
          (scheme load)
          (hp41 words)
          (hp41 calc)
          (hp41 keystrokes)
          (hp41 user))

  (begin

    ;; Return a calculator that also has the file's functions.  Raises an
    ;; error if there is a mistake in the file; the calculator you passed
    ;; in is never touched, so nothing is ever half loaded.
    (define (load-functions c file)
      (unless (file-exists? file)
        (error "no such file"))
      (if (scheme-file? file)
          (load-scheme c file)
          (add-keystroke-functions c (read-words file))))

    (define (scheme-file? file)
      (let ((size (string-length file)))
        (and (> size 4)
             (string=? (substring file (- size 4) size) ".scm"))))

    ;; Running the file calls add-one-number and friends, which leave
    ;; the new functions for us to collect.
    (define (load-scheme c file)
      (take-added-functions)            ; drop leftovers of a failed load
      (load file)
      (let loop ((c c) (functions (take-added-functions)))
        (if (null? functions)
            c
            (loop (calc-add-function c
                                     (car (car functions))
                                     (cdr (car functions)))
                  (cdr functions)))))

    ;;; --- Text files --------------------------------------------------

    ;; All the words in a file.  A # starts a comment.
    (define (read-words file)
      (call-with-input-file file
        (lambda (port)
          (let loop ((words '()))
            (let ((line (read-line port)))
              (if (eof-object? line)
                  words
                  (loop (append words
                                (split-words (without-comment line))))))))))

    (define (without-comment line)
      (let loop ((i 0))
        (cond ((= i (string-length line)) line)
              ((char=? (string-ref line i) #\#) (substring line 0 i))
              (else (loop (+ i 1))))))))
