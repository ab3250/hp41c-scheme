;;;; hp41/window.scm -- the GTK 4 window
;;;; hp41c-scheme v0.7.1 -- made by Claude AI
;;;
;;; The window owns one variable, `calc`.  A click or a key press
;;; replaces it with the next calculator and redraws the display.
;;; All the calculating happens in (hp41 calc), just as for the terminal.

(define-library (hp41 window)

  (export run-window)

  (import (scheme base)
          (scheme char)
          (gtk4)
          (only (chicken process-context) current-directory)
          (hp41 machine)
          (hp41 words)
          (hp41 calc)
          (hp41 loader)
          (hp41 keymap))

  (begin

    (define style-sheet "
      window.calculator { background: #e9ecef; }

      .screen {
        background: #16323d; color: #c9f2ea;
        border-radius: 14px; padding: 10px 14px;
      }
      .screen label  { font-family: monospace; }
      .screen .level { font-size: 13px; opacity: 0.65; }
      .screen .x     { font-size: 25px; font-weight: bold; }

      .status { color: #4a5a63; font-size: 12px; }

      window.calculator button {
        background: #ffffff; color: #1e2b31;
        border: none; border-radius: 17px;
        box-shadow: 0 1px 2px rgba(0,0,0,0.22); text-shadow: none;
        min-height: 36px; min-width: 44px; padding: 0 4px;
        font-size: 14px;
      }
      window.calculator button:hover  { background: #dff3ef; }
      window.calculator button:active { background: #b9e2da; }
      window.calculator button:focus-visible { outline: 2px solid #e4572e; }
      window.calculator button:disabled { opacity: 0.4; box-shadow: none; }

      window.calculator button.digit {
        background: #cfdadf; font-size: 18px; font-weight: bold;
      }
      window.calculator button.operator {
        background: #1f7a70; color: #ffffff;
        font-size: 18px; font-weight: bold;
      }
      window.calculator button.enter { background: #16323d; color: #ffffff; }
      window.calculator button.shift {
        background: #e4572e; color: #ffffff; font-size: 12px;
      }
      window.calculator button.digit:hover    { background: #bccbd2; }
      window.calculator button.operator:hover { background: #2a9287; }
      window.calculator button.enter:hover    { background: #24505f; }
      window.calculator button.shift:hover    { background: #f0704a; }

      /* While SHIFT is on, buttons show their second function. */
      window.calculator button.second {
        background: #fbe3da; color: #8f2c0f;
      }
      window.calculator button label.second {
        font-size: 14px; font-weight: normal;
      }
      window.calculator button.second:hover { background: #f7cdbd; }")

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

    ;; A button's labels, one for each keypad mode.  A GTK stack shows
    ;; one of its children at a time but is always as big as the largest.
    ;; So changing the label never changes the size of the button, and
    ;; the window stays still.
    (define (make-label-stack normal shifted letter)
      (let ((labels (gtk-stack-new)))
        (define (add name text css-class)
          (let ((label (gtk-label-new text)))
            (when css-class (gtk-widget-add-css-class label css-class))
            (gtk-stack-add-titled labels label name name)))
        (add "normal" normal #f)
        (add "shifted" shifted (if (string=? normal shifted) #f "second"))
        (add "letters" (or letter normal) (and letter "second"))
        labels))

    (define (make-grid spacing)
      (let ((grid (gtk-grid-new)))
        (gtk-grid-set-row-spacing grid 7)
        (gtk-grid-set-column-spacing grid spacing)
        (gtk-grid-set-column-homogeneous grid #t)
        grid))

    ;;; --- The window --------------------------------------------------

    ;; files: names of function files to load before starting
    (define (run-window files)
      (gtk-run "io.github.ab3250.hp41c-scheme"
               (lambda (app) (open-window app files))))

    (define (open-window app files)
      (define calc new-calc)            ; the calculator right now
      (define shifted? #f)              ; was SHIFT the last key?

      (define window (gtk-application-window-new app))
      (define level-t (make-label "level" 0.0))
      (define level-z (make-label "level" 0.0))
      (define level-y (make-label "level" 0.0))
      (define level-x (make-label "x" 1.0))
      (define status  (make-label "status" 0.0))
      (define loaded-grid (make-grid 7))
      (define loaded-names '())         ; functions that have a button
      (define keypad '())               ; (button widget labels) lists
      (define shown-mode #f)            ; how the keypad looks now

      ;;; Showing

      (define (show-calc)
        (let ((m (calc-machine calc)))
          (define (show-level label name letter)
            (gtk-label-set-text
             label (string-append name "  "
                                  (show-number m (machine-ref m letter)))))
          (show-level level-t "T" 't)
          (show-level level-z "Z" 'z)
          (show-level level-y "Y" 'y)
          (gtk-label-set-text level-x (calc-display calc))
          ;; A long message is cut short: hover to read all of it.
          (gtk-widget-set-tooltip-text level-x (calc-message calc))))

      ;;; Pressing

      ;; SHIFT belongs to the keypad, not to the calculator: it only
      ;; chooses which key the next button sends.
      (define (press key)
        (cond ((eq? key 'shift) (set-shift! (not shifted?)))
              (else
               (set! calc (calc-press calc key))
               (set! shifted? #f)
               (show-keypad)
               (show-calc))))

      (define (set-shift! on?)
        (unless (eq? on? shifted?)
          (set! shifted? on?)
          (show-keypad)))

      ;; What the buttons should look like depends on this.  Remember
      ;; what they show now, so that most presses redraw nothing.
      (define (keypad-mode)
        (cond ((calc-wants-letter? calc) 'letters)
              (shifted? 'shifted)
              (else 'normal)))

      (define (show-keypad)
        (unless (eq? shown-mode (keypad-mode))
          (set! shown-mode (keypad-mode))
          (for-each show-button keypad)))

      ;; The key a button sends right now, or #f for none.
      (define (current-key button)
        (if (and (calc-wants-letter? calc)
                 (not (eq? (button-key button #f) 'back)))
            (button-letter button)
            (button-key button shifted?)))

      ;; Give a button the label, color and tooltip for its key.  A key
      ;; that is a string is a note about a function not built yet.
      (define (show-button entry)
        (let* ((button  (list-ref entry 0))
               (widget  (list-ref entry 1))
               (labels  (list-ref entry 2))
               (key     (current-key button))
               (second? (case shown-mode
                          ((shifted) (not (eq? key 'shift)))
                          ((letters) (button-letter button))
                          (else #f))))
          (gtk-stack-set-visible-child-name labels
                                            (symbol->string shown-mode))
          (gtk-widget-set-sensitive widget (and key (not (string? key))))
          (gtk-widget-set-tooltip-text widget (if (string? key) key #f))
          (if second?
              (gtk-widget-add-css-class widget "second")
              (gtk-widget-remove-css-class widget "second"))))

      ;; Is this one of Ctrl+something or Alt+something?  Leave those
      ;; to GTK.
      (define (shortcut? state)
        (or (odd? (quotient state gdk-control-mask))
            (odd? (quotient state gdk-alt-mask))))

      ;; Returning #t tells GTK that we have dealt with the key.
      (define (key-pressed controller keyval keycode state)
        (let* ((name (or (gdk-keyval-name keyval) ""))
               (key  (and (not (shortcut? state))
                          ;; In "STO __", x means the X register.
                          (or (and (calc-asking? calc)
                                   (keyname->letter name))
                              (keyname->key name)))))
          (and key
               (begin (press key) #t))))

      ;;; Loading functions

      (define (load-file file)
        (guard (e ((error-object? e)
                   (gtk-label-set-text
                    status (string-append file ": " (error->string e)))))
          (set! calc (load-functions calc file))
          (gtk-label-set-text status (string-append "Loaded " file))
          (add-loaded-buttons)))

      (define (choose-file)
        (gtk-file-open window
                       (lambda (file) (when file (load-file file)))
                       title: "Load functions"
                       initial-folder: (current-directory)
                       filters: '(("Function files" "txt" "scm")
                                  ("All files" "*"))))

      ;; One button for each loaded function that has none yet.
      (define (add-loaded-buttons)
        (for-each
         (lambda (name)
           (unless (memq name loaded-names)
             (let ((place (length loaded-names)))
               (gtk-grid-attach loaded-grid
                                (make-button (symbol->string name) "loaded"
                                             (lambda () (press name)))
                                (modulo place 4) (quotient place 4) 1 1)
               (set! loaded-names (cons name loaded-names)))))
         (calc-added-names calc)))

      ;;; Building

      (define (build-screen)
        (let ((screen (gtk-box-new 'vertical 1)))
          (gtk-widget-add-css-class screen "screen")
          (gtk-box-append* screen level-t level-z level-y level-x)
          screen))

      ;; The key is looked up when you click, not now, because it
      ;; depends on SHIFT.
      (define (make-key button)
        (let* ((letter (button-letter button))
               (labels (make-label-stack
                        (button-label button #f)
                        (button-label button #t)
                        (and letter
                             (string-upcase (symbol->string letter)))))
               (widget (make-button
                        ""
                        (symbol->string (button-style button))
                        (lambda ()
                          (let ((key (current-key button)))
                            (when (and key (not (string? key)))
                              (press key)))))))
          (gtk-button-set-child widget labels)
          (set! keypad (cons (list button widget labels) keypad))
          widget))

      (define (build-keys)
        (let ((grid (make-grid 7)))
          (let loop-rows ((rows button-rows) (row 0))
            (unless (null? rows)
              (let loop-buttons ((buttons (car rows)) (column 0))
                (unless (null? buttons)
                  (let* ((button (car buttons))
                         (width  (button-width button))
                         (widget (make-key button)))
                    (gtk-grid-attach grid widget column row width 1)
                    (loop-buttons (cdr buttons) (+ column width)))))
              (loop-rows (cdr rows) (+ row 1))))
          (show-keypad)
          grid))

      (define (build-window)
        (let ((box  (gtk-box-new 'vertical 10))
              (keys (gtk-event-controller-key-new)))
          (gtk-load-css style-sheet)
          (gtk-widget-add-css-class window "calculator")
          (gtk-window-set-title window "HP-41C style calculator")
          (gtk-window-set-resizable window #f)
          (gtk-widget-set-margins box 14)
          (gtk-box-append* box
                           (build-screen)
                           (build-keys)
                           loaded-grid
                           (make-button "Load functions…" "function"
                                        choose-file)
                           status)
          (gtk-window-set-child window box)
          ;; Look at keys before the buttons do, so that Return is
          ;; always ENTER and never "press the focused button".
          (gtk-event-controller-set-propagation-phase keys 'capture)
          (g-signal-connect keys "key-pressed" key-pressed)
          (gtk-widget-add-controller window keys)))

      (build-window)
      (for-each load-file files)
      (show-calc)
      (gtk-window-present window))))
