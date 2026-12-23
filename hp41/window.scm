;;;; hp41/window.scm -- the GTK 4 window
;;;; hp41c-scheme v1.2.0 -- made by Claude AI
;;;
;;; The window owns one variable, `calc`.  A click or a key press
;;; replaces it with the next calculator and redraws the display.
;;; All the calculating happens in (hp41 calc), just as for the terminal.

(define-library (hp41 window)

  (export run-window)

  (import (scheme base)
          (scheme char)
          (gtk4)
          (scheme file)
          (scheme write)
          (only (chicken process-context) current-directory)
          (only (chicken file posix) file-modification-time)
          (hp41 machine)
          (hp41 words)
          (hp41 calc)
          (hp41 loader)
          (hp41 store)
          (hp41 keymap))

  (begin

    (define style-sheet "
      window.calculator { background: #26221f; }

      .screen {
        background: #b9bfa6; color: #1d2118;
        border: 3px solid #0f0d0c; border-radius: 6px;
        padding: 8px 12px;
      }
      .screen label  { font-family: monospace; }
      .screen .level { font-size: 13px; opacity: 0.7; }
      .screen .x     { font-size: 25px; font-weight: bold; }
      .annunciator   { font-size: 11px; font-weight: bold; }
      .screen.flash  { background: #f3eee6; }

      .status { color: #d9a441; font-size: 12px; }

      window.calculator button {
        background: #3b3531; color: #f3eee6;
        border: 1px solid #0f0d0c; border-radius: 16px;
        box-shadow: none; text-shadow: none;
        min-height: 32px; min-width: 44px; padding: 0 4px;
        font-size: 14px;
      }
      window.calculator button:hover    { background: #4d4640; }
      window.calculator button:active   { background: #6a6058; }
      window.calculator button:disabled { opacity: 0.4; }
      window.calculator button:focus-visible { outline: 2px solid #d9a441; }

      window.calculator button.digit {
        background: #57504a; font-size: 18px; font-weight: bold;
      }
      window.calculator button.operator {
        background: #484643; font-size: 18px; font-weight: bold;
      }
      window.calculator button.enter { background: #d9a441; color: #1b1815; }
      window.calculator button.shift {
        background: #b9bfa6; color: #1d2118; font-size: 12px;
      }
      window.calculator button.loaded { color: #f0c573; }
      window.calculator button.digit:hover    { background: #655d56; }
      window.calculator button.operator:hover { background: #5a5754; }
      window.calculator button.enter:hover    { background: #ebbd66; }
      window.calculator button.shift:hover    { background: #cdd3ba; }

      /* The Functions menu.  Square and without a shadow, because
         see-through edges turn black on a desktop with no compositor. */
      window.calculator popover > contents {
        background: #26221f; padding: 12px; margin: 0;
        border: 1px solid #6a6058; border-radius: 0; box-shadow: none;
      }
      .hint { color: #b9bfa6; font-size: 13px; }
      window.calculator switch         { background: #57504a; }
      window.calculator switch:checked { background: #d9a441; }

      /* The shifted function, printed above each key. */
      .legend {
        color: #b9bfa6; font-size: 11px; font-weight: bold;
        border-radius: 6px; padding: 0 2px;
      }
      .legend.lit   { background: #b9bfa6; color: #1d2118; }

      /* USER, PRGM and ALPHA. */
      window.calculator button.mode {
        font-size: 11px; font-weight: bold; min-height: 24px;
      }
      window.calculator grid button.on {
        background: #d9a441; color: #1b1815;
      }

      /* Keys that type a letter just now.  The word grid makes this rule
         stronger than the ones for each kind of key, in my-style.css
         too. */
      window.calculator grid button.letter {
        background: #b9bfa6; color: #1d2118;
      }
      window.calculator button label.letter {
        font-size: 14px; font-weight: normal;
      }

      /* Your own functions, on their keys in USER mode. */
      window.calculator button label.assigned {
        color: #f0c573; font-size: 12px; font-weight: normal;
      }
      .legend.assigned { color: #f0c573; }
      .legend.assigned.lit { background: #f0c573; color: #1d2118; }
      window.calculator grid button.letter:hover { background: #cdd3ba; }")

    ;;; --- Small helpers -----------------------------------------------

    (define (make-label css-class xalign)
      (let ((label (gtk-label-new "")))
        (gtk-widget-add-css-class label css-class)
        (gtk-label-set-xalign label xalign)
        ;; Shorten a long message with ... rather than widen the window.
        (set-property! label 'ellipsize "end")
        (set-property! label 'max-width-chars 10)
        (gtk-widget-set-hexpand label #t)
        label))

    (define (make-button text css-class on-click)
      (let ((button (gtk-button text on-click)))
        (gtk-widget-add-css-class button css-class)
        ;; Leave the keyboard with the window after a click.
        (set-property! button 'focus-on-click #f)
        (gtk-widget-set-hexpand button #t)
        button))

    ;; All of a button's labels: its name, its two letters, and `own`
    ;; for a function of yours.  A GTK stack shows one of its children at
    ;; a time but is always as big as the largest.  So changing the label
    ;; never changes the size of the button, and the window stays still.
    (define (make-label-stack button own)
      (let ((labels (gtk-stack-new)))
        (define (add name label css-class)
          (when css-class (gtk-widget-add-css-class label css-class))
          (gtk-stack-add-titled labels label name name))
        (define (letter shifted?)
          (let ((char (button-text button shifted?)))
            (gtk-label-new (cond ((not char) (button-label button #f))
                                 ((char=? char #\space) "space")
                                 (else (string char))))))
        (define (letter-class shifted?)
          (and (button-text button shifted?) "letter"))
        (add "key" (gtk-label-new (button-label button #f)) #f)
        (add "letter" (letter #f) (letter-class #f))
        (add "shifted letter" (letter #t) (letter-class #t))
        (add "assigned" own "assigned")
        labels))

    ;; A label that is cut short with ... if it doesn't fit.
    (define (make-short-label)
      (let ((label (gtk-label-new "")))
        (set-property! label 'ellipsize "end")
        (set-property! label 'max-width-chars 1)
        label))

    (define (count-lines text)
      (let loop ((chars (string->list text)) (lines 1))
        (cond ((null? chars) lines)
              ((char=? (car chars) #\newline) (loop (cdr chars) (+ lines 1)))
              (else (loop (cdr chars) lines)))))

    (define (read-all port)
      (let loop ((text ""))
        (let ((more (read-string 4096 port)))
          (if (eof-object? more)
              text
              (loop (string-append text more))))))

    ;; Add or remove a CSS class.
    (define (set-css-class! widget name on?)
      (if on?
          (gtk-widget-add-css-class widget name)
          (gtk-widget-remove-css-class widget name)))

    (define (make-grid spacing)
      (let ((grid (gtk-grid-new)))
        (gtk-grid-set-row-spacing grid 5)
        (gtk-grid-set-column-spacing grid spacing)
        (gtk-grid-set-column-homogeneous grid #t)
        grid))

    ;;; --- The window --------------------------------------------------

    ;; arguments: what came after the program's name on the command line
    (define (run-window arguments)
      (guard (e ((error-object? e)
                 (complain (error->string e))
                 (complain usage)))
        (let ((options (parse-arguments arguments)))
          (if options
              (run-with (open-store (car options)) (cdr options))
              (complain usage)))))

    (define (complain text)
      (write-string text (current-error-port))
      (newline (current-error-port)))

    ;; GTK runs one copy for each name.  Starting a second one brings the
    ;; first to the front, so two windows never save over each other.
    ;; Another folder is another calculator, so it gets another name.
    (define (run-with store files)
      (let ((present #f))
        (gtk-run (application-name (store-folder store))
                 (lambda (app)
                   (if present
                       (present)
                       (set! present (open-window app store files)))))))

    (define (application-name folder)
      (let ((name "io.github.ab3250.hp41c-scheme"))
        (if (string=? folder (default-folder))
            name
            (string-append name ".folder" (number->string (hash folder))))))

    ;; A number that stands for a text.
    (define (hash text)
      (let loop ((chars (string->list text)) (sum 7))
        (if (null? chars)
            sum
            (loop (cdr chars)
                  (modulo (+ (* sum 31) (char->integer (car chars)))
                          1000000007)))))

    ;; Returns a procedure that brings the window to the front.
    (define (open-window app store files)
      (define calc (store-calc store))  ; the calculator right now
      (define shifted? #f)              ; was SHIFT the last key?

      (define window (gtk-application-window-new app))
      (define level-t (make-label "level" 0.0))
      (define level-z (make-label "level" 0.0))
      (define level-y (make-label "level" 0.0))
      (define level-x (make-label "x" 1.0))
      (define annunciator (make-label "annunciator" 1.0))
      (define status  (make-label "status" 0.0))
      (define menu (gtk-popover-new))
      (define loaded-scroll (gtk-scrolled-window-new))
      (define hint (gtk-label-new "No functions loaded yet"))
      (define loaded-names #f)          ; the functions in the menu
      (define keypad '())               ; (button widget labels own legend)
      (define shown-state #f)           ; how the keypad looks now
      (define news (or (store-news store) "")) ; what to tell you
      (define waiting? #f)              ; is a timer set for a program?
      (define style (gtk-style-sheet-new))
      (define style-date #f)            ; when my-style.css was changed
      (define screen (gtk-box-new 'vertical 1))

      ;;; Showing

      (define (show-calc)
        (let ((m (calc-machine calc)))
          ;; In PRGM mode the lines before this one take the place of
          ;; the stack.
          (define (show-level label name letter offset)
            (gtk-label-set-text
             label
             (if (calc-editing? calc)
                 (calc-line-text calc offset)
                 (string-append name "  "
                                (show-number m (machine-ref m letter))))))
          (show-level level-t "T" 't -3)
          (show-level level-z "Z" 'z -2)
          (show-level level-y "Y" 'y -1)
          (gtk-label-set-text level-x (calc-display calc))
          ;; A long message is cut short: hover to read all of it.
          (gtk-widget-set-tooltip-text level-x (calc-message calc))
          (gtk-label-set-text status (or (advice) news))))

      ;; What to do next, when the calculator is waiting for a name or
      ;; a key.
      (define (advice)
        (case (keypad-mode)
          ((name)
           (case (calc-verb calc)
             ((gto) "2 digits, or ALPHA name. For a new program: . .")
             ((lbl) "2 digits, or ALPHA name ALPHA")
             (else  "Press ALPHA to spell it, or pick from Functions")))
          ((running) "Press R/S to stop")
          ((text) (and (calc-wants-name? calc)
                       "Spell the name, then press ALPHA"))
          ((assign) "Now press the key to put it on")
          (else #f)))

      ;;; Pressing

      ;; SHIFT belongs to the keypad, not to the calculator: it only
      ;; chooses which key the next button sends.
      (define (press key)
        (set! news "")
        (cond ((eq? key 'shift) (set-shift! (not shifted?)))
              ((eq? key 'catalog)
               (set-shift! #f)
               (gtk-popover-popup menu))
              (else (now (calc-press calc key)))))

      ;; Replace the calculator and show the new one.
      (define (now next)
        (set! calc next)
        (set! shifted? #f)
        (when (calc-beep? calc)
          (beep)
          (set! calc (calc-clear-beep calc)))
        (show-keypad)
        (show-menu)
        (show-calc)
        (carry-on))

      ;; A program that isn't finished runs a little at a time, from a
      ;; timer.  In between, GTK can draw and hear the keyboard.  A pause
      ;; is just a longer wait.
      (define (carry-on)
        (when (and (calc-running? calc) (not waiting?))
          (set! waiting? #t)
          (g-timeout-add (if (calc-paused? calc) 1000 1)
                         (lambda ()
                           (set! waiting? #f)
                           (cond ((calc-paused? calc)
                                  (now (calc-resume calc)))
                                 ((calc-running? calc)
                                  (now (calc-tick calc 2000))))
                           #f))))      ; don't repeat the timer

      ;; Beep, and flash the display in case the sound is off.
      (define (beep)
        (gdk-beep)
        (gtk-widget-add-css-class screen "flash")
        (g-timeout-add 150
                       (lambda ()
                         (gtk-widget-remove-css-class screen "flash")
                         #f)))

      ;; A function picked from the menu answers XEQ or ASN, if one of
      ;; them is waiting for a name.  Otherwise it runs.
      (define (pick name)
        (now (if (calc-wants-name? calc)
                 (calc-answer-name calc (symbol->string name))
                 (calc-run calc name))))

      (define (set-shift! on?)
        (unless (eq? on? shifted?)
          (set! shifted? on?)
          (show-keypad)))

      ;; What the calculator is waiting for decides what the keys do.
      (define (keypad-mode)
        (cond ((calc-running? calc)      'running)
              ((calc-wants-letter? calc) 'letters)      ; STO . _
              ((calc-wants-text? calc)   'text)         ; ALPHA
              ((calc-wants-name? calc)   'name)         ; XEQ __
              ((calc-wants-key? calc)    'assign)       ; ASN CUBE _
              (else 'normal)))

      ;; Redraw the buttons, but only if something about them changed.
      (define (show-keypad)
        (let ((state (list (keypad-mode) (calc-verb calc) shifted?
                           (calc-user? calc) (calc-editing? calc))))
          (unless (equal? state shown-state)
            (set! shown-state state)
            (gtk-label-set-text
             annunciator
             (string-append (if (calc-user? calc) " USER" "")
                            (if (calc-editing? calc) " PRGM" "")
                            (if shifted? " SHIFT" "")
                            (if (calc-wants-text? calc) " ALPHA" "")))
            (for-each show-button keypad))))

      ;; The key or character a button sends right now, or #f for none.
      (define (current-key button)
        (let* ((key  (button-key button shifted?))
               (back (and (eq? (button-key button #f) 'back) key)))
          (case (keypad-mode)
            ((letters) (or back (button-letter button)))
            ((text)    (or back
                           (and (memv key '(alpha shift)) key)
                           (button-text button shifted?)))
            ((name)    (or back
                           (and (eq? key 'alpha) key)
                           (and (calc-wants-label? calc) (label-key? key)
                                key)))
            ((running) (and (eq? (button-key button #f) 'r/s) 'r/s))
            ((assign)  (and (not (memv key '(user prgm alpha catalog))) key))
            (else      key))))

      ;; Digits make a label.  GTO also takes a point.
      (define (label-key? key)
        (and (char? key)
             (or (not (char=? key #\.)) (eq? (calc-verb calc) 'gto))))

      ;; The function you put on this key, if USER mode is on.
      (define (assigned key)
        (and (calc-user? calc) (calc-assigned calc key)))

      ;; Which of its labels a button shows: see make-label-stack.
      (define (current-label button)
        (case (keypad-mode)
          ((letters) (if (button-letter button) "letter" "key"))
          ((text)    (if shifted? "shifted letter" "letter"))
          (else      (if (assigned (button-key button #f))
                         "assigned"
                         "key"))))

      ;; Is this mode button lit?
      (define (on? key)
        (or (and (eq? key 'user) (calc-user? calc))
            (and (eq? key 'prgm) (calc-editing? calc))
            (and (eq? key 'alpha) (calc-wants-text? calc))))

      ;; Make a button match the keypad.
      (define (show-button entry)
        (let* ((button   (list-ref entry 0))
               (widget   (list-ref entry 1))
               (labels   (list-ref entry 2))
               (own      (list-ref entry 3))
               (legend   (list-ref entry 4))
               (key      (current-key button))
               (first    (button-key button #f))
               (second   (button-key button #t))
               (mine     (assigned first))
               (mine-too (and (not (eqv? first second)) (assigned second))))
          (when mine (gtk-label-set-text own (symbol->string mine)))
          (gtk-stack-set-visible-child-name labels (current-label button))
          (gtk-widget-set-sensitive widget (and key #t))
          (gtk-widget-set-tooltip-text
           widget
           (and mine (symbol->string mine)))
          (set-css-class! widget "on" (on? first))
          (set-css-class! widget "letter"
                          (and (memq (keypad-mode) '(letters text))
                               (or (char? key) (button-letter button))
                               key))
          (show-legend legend button mine-too)
          (set-css-class! legend "lit"
                          (and shifted? key (memq (keypad-mode)
                                                  '(normal assign))
                               (not (eqv? first second))))))

      ;; The small print: the shifted function, or yours if you put one
      ;; there.
      (define (show-legend legend button mine)
        (let ((name (and mine (symbol->string mine))))
          (gtk-label-set-text legend (or name (button-label button #t)))
          ;; A long name of your own must not widen the keypad.
          (set-property! legend 'max-width-chars (if mine 8 -1))
          (gtk-widget-set-tooltip-text legend name)
          (set-css-class! legend "assigned" mine)))

      ;; Is this one of Ctrl+something or Alt+something?  Leave those
      ;; to GTK.
      (define (shortcut? state)
        (or (odd? (quotient state gdk-control-mask))
            (odd? (quotient state gdk-alt-mask))))

      ;; Returning #t tells GTK that we have dealt with the key.
      (define (key-pressed controller keyval keycode state)
        (let ((name (or (gdk-keyval-name keyval) "")))
          (cond ((get-property menu 'visible) #f)  ; the menu wants its keys
                ((shortcut? state) (shortcut name))
                ((pc-key name (code->char (gdk-keyval-to-unicode keyval)))
                 => (lambda (key) (press key) #t))
                ((and (string=? name "f") (eq? (keypad-mode) 'normal))
                 (gtk-popover-popup menu)
                 #t)
                (else #f))))

      ;; Ctrl+C copies X and Ctrl+V pastes a number.
      (define (shortcut name)
        (cond ((member name '("c" "C")) (copy) #t)
              ((member name '("v" "V")) (paste) #t)
              ((member name '("q" "Q")) (gtk-window-close window) #t)
              (else #f)))

      ;; Every digit of X, without commas, so that other programs can
      ;; read it.
      (define (copy)
        (let ((x (hp->text (machine-ref (calc-machine calc) 'x))))
          (gtk-clipboard-set-text window x)
          (tell (string-append "Copied " x))))

      (define (paste)
        (gtk-clipboard-get-text
         window
         (lambda (text)
           (let ((number (and text (pasted-number text))))
             (cond (number
                    (set! news "")
                    (now (calc-enter-number calc number)))
                   (else
                    (tell "There is no number to paste")))))))

      (define (tell text)
        (set! news text)
        (show-calc))

      ;; What a key on the PC keyboard means just now, or #f.
      (define (pc-key name char)
        (define (is? . names) (member name names))
        (case (keypad-mode)
          ((running) (and (is? "space" "Escape") 'r/s))
          ((text)
           (cond ((is? "Return" "KP_Enter" "Escape") 'alpha)
                 ((is? "BackSpace") 'back)
                 ((is? "Delete") 'clx)
                 (else char)))
          ((name)
           (cond ((is? "Return" "KP_Enter") 'alpha)
                 ((is? "BackSpace" "Escape") 'back)
                 ((and (calc-wants-label? calc) (keyname->key name))
                  => (lambda (key)
                       (if (char? key) key (spell char))))
                 (else (spell char))))
          (else
           (or (and (is? "Escape") (calc-waiting?) 'back)
               ;; In "STO __", x means the X register.
               (and (calc-asking? calc) (keyname->letter name))
               (keyname->key name)))))

      ;; Start on a name with its first letter, without ALPHA.
      (define (spell char)
        (when char (press 'alpha))
        char)

      (define (calc-waiting?)
        (or (calc-asking? calc) (calc-wants-key? calc)))

      ;;; Loading and saving

      ;; Show what went wrong, or what went well.
      (define (report-on file message action)
        (guard (e ((error-object? e)
                   (set! news (string-append file ": " (error->string e)))))
          (action)
          (set! news (string-append message file)))
        (show-menu)
        (show-calc))

      ;; The dialogs open where you were last time.
      (define (last-folder)
        (let ((folder (setting store 'last-folder)))
          (if (and (string? folder) (file-exists? folder))
              folder
              (current-directory))))

      (define (load-file file)
        (report-on file "Loaded "
                   (lambda () (set! calc (load-functions calc file)))))

      (define (save-file file)
        (report-on file "Saved " (lambda () (save-programs calc file))))

      (define file-filters
        '(("Function files" "txt" "scm") ("All files" "*")))

      ;; What to do with the file you chose in a dialog.  The next dialog
      ;; opens in the same folder.
      (define (with-chosen action)
        (lambda (file)
          (when file
            (guard (e ((error-object? e) #f))   ; not worth a message
              (set-setting! store 'last-folder (folder-of file)))
            (action file))))

      (define (choose-load)
        (gtk-file-open window
                       (with-chosen load-file)
                       title: "Load functions"
                       initial-folder: (last-folder)
                       filters: file-filters))

      (define (choose-save)
        (gtk-file-save window
                       (with-chosen save-file)
                       title: "Save programs"
                       initial-name: "my-programs.txt"
                       initial-folder: (last-folder)))

      ;; A button for each function of yours.  Make them all again when
      ;; the list has changed.
      (define (show-menu)
        (let ((names (calc-added-names calc)))
          (unless (equal? names loaded-names)
            (set! loaded-names names)
            (gtk-widget-set-visible hint (null? names))
            (gtk-widget-set-visible loaded-scroll (pair? names))
            (let ((grid (make-grid 7)))
              (gtk-widget-set-margins grid 3)
              (let loop ((names names) (place 0))
                (unless (null? names)
                  (gtk-grid-attach grid (make-menu-button (car names))
                                   (modulo place 4) (quotient place 4) 1 1)
                  (loop (cdr names) (+ place 1))))
              (gtk-scrolled-window-set-child loaded-scroll grid)))))

      (define (make-menu-button name)
        (make-button (symbol->string name) "loaded"
                     (lambda ()
                       (gtk-popover-popdown menu)
                       (pick name))))

      ;;; Building

      (define (build-screen)
        (let ((top (gtk-box-new 'horizontal 4)))
          (gtk-widget-add-css-class screen "screen")
          (gtk-box-append* top level-t annunciator)
          (gtk-box-append* screen top level-z level-y level-x)
          screen))

      ;; The key is looked up when you click, not now, because it
      ;; depends on SHIFT, USER and ALPHA.
      (define (make-key button)
        (let* ((own    (make-short-label))
               (labels (make-label-stack button own))
               (legend (gtk-label-new (button-label button #t)))
               (cell   (gtk-box-new 'vertical 1))
               (widget (make-button
                        ""
                        (symbol->string (button-style button))
                        (lambda ()
                          (let ((key (current-key button)))
                            (when key (press key)))))))
          (gtk-widget-add-css-class legend "legend")
          (gtk-widget-set-halign legend 'center)
          (set-property! legend 'ellipsize "end")
          ;; USER, PRGM and ALPHA have no small print.
          (gtk-widget-set-visible legend
                                  (not (eq? (button-style button) 'mode)))
          (gtk-button-set-child widget labels)
          (gtk-box-append* cell legend widget)
          (set! keypad (cons (list button widget labels own legend) keypad))
          cell))

      (define (build-keys)
        (let ((grid (make-grid 7)))
          (let loop-rows ((rows button-rows) (row 0))
            (unless (null? rows)
              (let loop-buttons ((buttons (car rows)) (column 0))
                (unless (null? buttons)
                  (let* ((button (car buttons))
                         (width  (button-width button)))
                    (gtk-grid-attach grid (make-key button)
                                     column row width 1)
                    (loop-buttons (cdr buttons) (+ column width)))))
              (loop-rows (cdr rows) (+ row 1))))
          (show-keypad)
          grid))

      ;; A button that opens a menu of the loaded functions.  They live
      ;; there, and not on the keypad, so the window stays the same
      ;; however many you load.
      (define (build-menu)
        (let ((button (gtk-menu-button-new))
              (box    (gtk-box-new 'vertical 10)))
          (gtk-widget-add-css-class hint "hint")
          ;; Grow with the list, then scroll if it gets very long.
          (gtk-scrolled-window-set-policy loaded-scroll 'never 'automatic)
          (set-property! loaded-scroll 'propagate-natural-height #t)
          (set-property! loaded-scroll 'max-content-height 320)
          (gtk-box-append* box
                           hint
                           loaded-scroll
                           (menu-command "Load functions…" choose-load)
                           (menu-command "Save programs…" choose-save)
                           (menu-command "Settings…" open-settings))
          (show-menu)
          (gtk-popover-set-child menu box)
          (gtk-popover-set-has-arrow menu #f)
          (gtk-menu-button-set-label button "Functions")
          (set-property! button 'popover menu)
          button))

      (define (menu-command text action)
        (make-button text "load" (lambda ()
                                   (gtk-popover-popdown menu)
                                   (action))))

      (define (build-window)
        (let ((box  (gtk-box-new 'vertical 10))
              (keys (gtk-event-controller-key-new)))
          (load-style)
          (gtk-widget-add-css-class window "calculator")
          (gtk-window-set-title window "HP-41C style calculator")
          (gtk-window-set-resizable window #f)
          (gtk-widget-set-margins box 14)
          (gtk-box-append* box
                           (build-screen)
                           (build-keys)
                           (build-menu)
                           status)
          (gtk-window-set-child window box)
          ;; Look at keys before the buttons do, so that Return is
          ;; always ENTER and never "press the focused button".
          (gtk-event-controller-set-propagation-phase keys 'capture)
          (g-signal-connect keys "key-pressed" key-pressed)
          (gtk-widget-add-controller window keys)))

      ;;; Remembering

      ;; Save every few seconds if something changed, and when the window
      ;; closes.  So even a power cut costs you very little.
      (define (save-now)
        (let ((problem (store-save! store calc)))
          (when problem (tell problem))))

      ;;; Colors

      ;; Your own style sheet: in the calculator's folder, or in the
      ;; folder you started from.
      (define (own-style-file)
        (let ((kept (store-file store "my-style.css")))
          (cond ((file-exists? kept) kept)
                ((file-exists? "my-style.css") "my-style.css")
                (else #f))))

      ;; It goes after ours, where it wins over the same rule above.
      (define (load-style)
        (let* ((file (own-style-file))
               (own  (if file (call-with-input-file file read-all) ""))
               (problem (gtk-style-sheet-load!
                         style (string-append style-sheet "\n" own))))
          (set! style-date (and file (file-modification-time file)))
          (when problem
            (set! news (string-append
                        "my-style.css, line "
                        (number->string (- (car problem)
                                           (count-lines style-sheet)))
                        ": " (cdr problem))))))

      ;; Did you save a change to it?  Then use it at once.
      (define (watch-style)
        (let ((file (own-style-file)))
          (unless (eqv? style-date (and file (file-modification-time file)))
            (set! news "Colors changed")
            (load-style)
            (show-calc))))

      ;;; Settings

      (define (open-settings)
        (let ((dialog (gtk-window-new))
              (box    (gtk-box-new 'vertical 12)))
          (gtk-widget-add-css-class dialog "calculator")
          (gtk-window-set-title dialog "Settings")
          (gtk-window-set-transient-for dialog window)
          (gtk-window-set-modal dialog #t)
          (gtk-window-set-resizable dialog #f)
          (gtk-widget-set-margins box 18)
          (gtk-box-append*
           box
           (make-switch "Remember everything when I quit" 'remember)
           (make-switch "Load the functions folder at start" 'functions)
           (make-note "Everything is kept in" #f)
           (make-note (store-folder store) #t)
           (make-button "Close" "load"
                        (lambda () (gtk-window-destroy dialog))))
          (gtk-window-set-child dialog box)
          (gtk-window-present dialog)))

      (define (make-switch text name)
        (let ((row    (gtk-box-new 'horizontal 24))
              (label  (gtk-label-new text))
              (switch (gtk-switch-new)))
          (gtk-widget-add-css-class label "hint")
          (gtk-widget-set-hexpand label #t)
          (gtk-widget-set-halign label 'start)
          (gtk-switch-set-active switch (setting store name))
          (g-signal-connect
           switch "notify::active"
           (lambda (switch what)
             (guard (e ((error-object? e) (tell (error->string e))))
               (set-setting! store name (gtk-switch-get-active switch)))))
          (gtk-box-append* row label switch)
          row))

      ;; copy?: can you select the text with the mouse?
      (define (make-note text copy?)
        (let ((label (gtk-label-new text)))
          (gtk-widget-add-css-class label "hint")
          (gtk-widget-set-halign label 'start)
          (set-property! label 'selectable copy?)
          label))

      (build-window)
      (for-each load-file files)
      (show-keypad)
      (show-menu)
      (show-calc)
      (gtk-window-present window)
      (g-signal-connect window "close-request"
                        (lambda (window)
                          (save-now)
                          #f))          ; yes, do close
      (g-timeout-add 3000 (lambda () (save-now) #t))
      (g-timeout-add 1000 (lambda () (watch-style) #t))
      (lambda () (gtk-window-present window)))))
