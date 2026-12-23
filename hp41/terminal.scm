;;;; hp41/terminal.scm -- use the calculator from a terminal
;;;; hp41c-scheme v1.2.0 -- made by Claude AI
;;;
;;; You type words separated by spaces, such as "3 4 +".  Each word is
;;; a key or a whole number.

(define-library (hp41 terminal)

  (export press-line run-terminal)

  (import (scheme base)
          (only (chicken base) sleep)
          (only (chicken process signal) set-signal-handler! signal/int)
          (scheme char)
          (scheme write)
          (hp41 words)
          (hp41 machine)
          (hp41 calc)
          (hp41 loader)
          (hp41 store))

  (begin

    ;;; --- Words -------------------------------------------------------

    ;; A key's name wins, so "-" is subtract.  Then try a number.
    (define (press-word c word)
      (let ((name (word->name word)))
        (cond ((calc-asking? c) (press-answer c name))
              ((calc-wants-name? c)
               (calc-answer-name c (if (string=? word "\"\"") "" word)))
              ((quoted-text word)
               => (lambda (text) (calc-enter-text c text)))
              ((calc-wants-key? c) (press-assign c word name))
              ((calc-key? c name) (calc-press c name))
              ((number-word? word)
               (calc-enter-number c word))
              (else (calc-press c name)))))       ; NONEXISTENT

    ;; The word after STO and friends: an operator, as in "sto + 5", or
    ;; the answer itself.
    (define (press-answer c name)
      (if (memq name '(+ - * /))
          (calc-press c name)
          (calc-answer c (symbol->string name))))

    ;; The key after "asn cube".  Digits and the point are characters.
    (define (press-assign c word name)
      (let ((key (if (and (= (string-length word) 1)
                          (string->number (string-append word "0")))
                     (string-ref word 0)
                     name)))
        (if (calc-key? c key)
            (calc-press c key)
            (calc-run c name))))                ; NONEXISTENT

    ;; "alpha Hello there": the rest of the line goes into ALPHA.
    (define (press-text c words)
      (let loop ((c (calc-press c 'alpha)) (words words) (space? #f))
        (if (null? words)
            (calc-press c 'alpha)
            (loop (press-all (if space? (calc-press c #\space) c)
                             (string->list (car words)))
                  (cdr words)
                  #t))))

    (define (press-all c keys)
      (if (null? keys)
          c
          (press-all (calc-press c (car keys)) (cdr keys))))

    ;; Run every word on the line.  Stop at an error, so that later
    ;; words do not go on with the wrong numbers.
    (define (press-line c line)
      (let loop ((c c) (words (split-words line)))
        (cond ((null? words) (calc-end-entry c))
              ((calc-running? c) (loop (finish-running c) words))
              ((and (word-is? (car words) "alpha")
                    (not (calc-wants-name? c)))
               (press-text c (cdr words)))
              (else
               (let ((next (finish-running (press-word c (car words)))))
                 (if (calc-message next)
                     next
                     (loop next (cdr words))))))))

    (define (word-is? word name)
      (string=? (string-downcase word) name))

    ;;; --- Running programs --------------------------------------------

    ;; Ctrl-C stops a program, like R/S on the keypad.
    (define stop-wanted? #f)

    (define (watch-for-ctrl-c)
      (set-signal-handler! signal/int
                           (lambda (signal) (set! stop-wanted? #t))))

    ;; Keep going until the program stops.  PSE shows X for a second.
    (define (finish-running c)
      (set! stop-wanted? #f)
      (let loop ((c (ring c)))
        (cond ((not (calc-running? c)) c)
              (stop-wanted? (calc-stop c))
              ((calc-paused? c)
               (say "  X  " (calc-display c))
               (sleep 1)
               (loop (ring (calc-resume c))))
              (else (loop (ring (calc-tick c 5000)))))))

    (define (ring c)
      (cond ((calc-beep? c)
             (write-string "\a")
             (flush-output-port)
             (calc-clear-beep c))
            (else c)))

    ;;; --- The loop ----------------------------------------------------

    (define (say . things)
      (for-each display things)
      (newline))

    (define (show c)
      (if (calc-editing? c) (show-lines c) (show-stack c)))

    ;; In PRGM mode, show the lines before this one instead of the stack.
    (define (show-lines c)
      (say "     " (calc-line-text c -2))
      (say "     " (calc-line-text c -1))
      (say "  >  " (calc-display c)))

    (define (show-stack c)
      (let ((m (calc-machine c)))
        (say "  T  " (show-number m (machine-ref m 't)))
        (say "  Z  " (show-number m (machine-ref m 'z)))
        (say "  Y  " (show-number m (machine-ref m 'y)))
        (say "  X  " (calc-display c))))

    (define (help c)
      (say "Type numbers and functions separated by spaces: 3 4 + 2 *")
      (say "An empty line is ENTER.  Functions:")
      (for-each (lambda (name) (display " ") (display name))
                (calc-function-names c))
      (newline)
      (say "Memory: 5 sto 1, rcl 1, sto + 1.  Display: fix 2, sci 4, all.")
      (say "Your keys: asn cube ln, then user.  Text: alpha Hello, aview.")
      (say "Programs: prgm to write one, list NAME, save FILE, load FILE.")
      (say "Also: xeq NAME, back, help, quit.  Ctrl-C stops a program."))

    (define (command? words name)
      (word-is? (car words) name))

    ;; Load files one after another.  A file with a mistake in it is
    ;; reported and skipped, and the calculator carries on without it.
    (define (load-files c files)
      (if (null? files)
          c
          (load-files (load-file c (car files)) (cdr files))))

    (define (load-file c file)
      (guard (e ((error-object? e)
                 (say "Could not load " file ": " (error->string e))
                 c))
        (let ((loaded (load-functions c file)))
          (say "Loaded " file)
          loaded)))

    (define (save-file c words)
      (guard (e ((error-object? e)
                 (say "Could not save: " (error->string e))))
        (when (null? words)
          (error "save needs a file name, such as my.txt"))
        (save-programs c (car words))
        (say "Saved " (car words))))

    ;; "list cube" shows a program, and "list" shows them all.
    (define (list-programs c words)
      (if (null? words)
          (say (calc-programs-text c))
          (let ((lines (calc-program-lines c (word->name (car words)))))
            (if lines
                (for-each (lambda (line) (say "  " line)) lines)
                (say "No program called " (car words))))))

    ;; arguments: what came after the program's name on the command line
    (define (run-terminal arguments)
      (guard (e ((error-object? e)
                 (say (error->string e))
                 (say usage)))
        (let ((options (parse-arguments arguments)))
          (if options
              (use-store (open-store (car options)) (cdr options))
              (say usage)))))

    (define (use-store store files)
      (say "HP-41C style calculator, v1.2.0.  Type help or quit.")
      (when (store-news store) (say (store-news store)))
      (watch-for-ctrl-c)
      (let loop ((c (load-files (store-calc store) files)))
        ;; Save after every line, so nothing is lost if the power goes.
        (let ((problem (store-save! store c)))
          (when problem (say problem)))
        (show c)
        (display (string-append (if (calc-user? c) "USER" "")
                                (if (calc-editing? c) "PRGM" "")
                                "> "))
        (flush-output-port)
        (let ((line (read-line)))
          (if (eof-object? line)
              (newline)
              (let ((words (split-words line)))
                (cond ((null? words) (loop (calc-press c 'enter)))
                      ((command? words "quit") (say "Bye."))
                      ((command? words "help") (help c) (loop c))
                      ((command? words "load")
                       (loop (load-files c (cdr words))))
                      ((command? words "save")
                       (save-file c (cdr words))
                       (loop c))
                      ((command? words "list")
                       (list-programs c (cdr words))
                       (loop c))
                      (else (loop (press-line c line)))))))))))
