;;;; hp41/loader.scm -- load functions from a file
;;;; hp41c-scheme v0.9.0 -- made by Claude AI

(define-library (hp41 loader)

  (export load-functions save-programs)

  (import (scheme base)
          (scheme file)
          (scheme load)
          (hp41 words)
          (hp41 calc)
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
          (calc-add-programs c (read-words file))))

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

    ;; All the words in a file.
    (define (read-words file)
      (call-with-input-file file
        (lambda (port)
          (let loop ((words '()))
            (let ((line (read-line port)))
              (if (eof-object? line)
                  words
                  (loop (append words (split-words line)))))))))

    (define first-line "# Programs saved by hp41c-scheme")

    ;; Write your programs to a file that can be loaded again.  Raises an
    ;; error if there are none.
    (define (save-programs c file)
      (let ((text (calc-programs-text c)))
        (when (string=? text "")
          (error "no programs with a name to save"))
        (when (scheme-file? file)
          (error "programs are text, so the name can't end in .scm"))
        ;; Replace a file we saved before, but never one you wrote: your
        ;; comments would be lost.
        (when (file-exists? file)
          (unless (equal? (call-with-input-file file read-line) first-line)
            (error "there is already a file that save did not make"))
          (delete-file file))
        (call-with-output-file file
          (lambda (port)
            (write-string first-line port)
            (write-string "\n\n" port)
            (write-string text port)))))))
