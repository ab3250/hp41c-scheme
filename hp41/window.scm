;;;; hp41/window.scm -- the GTK 4 window
;;;; hp41c-scheme v0.7.4 -- made by Claude AI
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
        background: #706d69; font-size: 18px; font-weight: bold;
      }
      window.calculator button.enter { background: #d9a441; color: #1b1815; }
      window.calculator button.shift {
        background: #b9bfa6; color: #1d2118; font-size: 12px;
      }
      window.calculator button.loaded { color: #f0c573; }
      window.calculator button.digit:hover    { background: #655d56; }
      window.calculator button.operator:hover { background: #85817c; }
      window.calculator button.enter:hover    { background: #ebbd66; }
      window.calculator button.shift:hover    { background: #cdd3ba; }

      /* The Functions menu.  Square and without a shadow, because
         see-through edges turn black on a desktop with no compositor. */
      window.calculator popover > contents {
        background: #26221f; padding: 12px; margin: 0;
        border: 1px solid #6a6058; border-radius: 0; box-shadow: none;
      }
      .hint { color: #b9bfa6; font-size: 13px; }

      /* The shifted function, printed above each key. */
      .legend {
        color: #b9bfa6; font-size: 11px; font-weight: bold;
        border-radius: 6px; padding: 0 2px;
      }
      .legend.later { opacity: 0.4; }
      .legend.lit   { background: #b9bfa6; color: #1d2118; }

      /* The five keys that pick a stack letter, after STO and a point. */
      window.calculator button.letter { background: #b9bfa6; color: #1d2118; }
      window.calculator button label.letter {
        font-size: 14px; font-weight: normal;
      }
      window.calculator button.letter:hover { background: #cdd3ba; }")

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

    ;; A key's label, and its stack letter if it has one.  A GTK stack
    ;; shows one of its children at a time but is always as big as the
    ;; largest.  So changing the label never changes the size of the
    ;; button, and the window stays still.
    (define (make-label-stack label letter)
      (let ((labels        (gtk-stack-new))
            (letter-label  (gtk-label-new (or letter label))))
        (when letter (gtk-widget-add-css-class letter-label "letter"))
        (gtk-stack-add-titled labels (gtk-label-new label) "key" "key")
        (gtk-stack-add-titled labels letter-label "letter" "letter")
        labels))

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
      (define annunciator (make-label "annunciator" 1.0))
      (define status  (make-label "status" 0.0))
      (define menu (gtk-popover-new))
      (define loaded-grid (make-grid 7))
      (define loaded-scroll (gtk-scrolled-window-new))
      (define hint (gtk-label-new "No functions loaded yet"))
      (define loaded-names '())         ; functions that have a button
      (define keypad '())               ; (button widget labels legend)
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
          (gtk-label-set-text annunciator
                              (if (eq? shown-mode 'shifted) "SHIFT" ""))
          (for-each show-button keypad)))

      ;; The key a button sends right now, or #f for none.
      (define (current-key button)
        (if (and (calc-wants-letter? calc)
                 (not (eq? (button-key button #f) 'back)))
            (button-letter button)
            (button-key button shifted?)))

      ;; Make a button match the keypad's mode.  A key that is a string
      ;; is a note about a function not built yet.
      (define (show-button entry)
        (let* ((button   (list-ref entry 0))
               (widget   (list-ref entry 1))
               (labels   (list-ref entry 2))
               (legend   (list-ref entry 3))
               (key      (current-key button))
               (letters? (eq? shown-mode 'letters)))
          (gtk-stack-set-visible-child-name labels
                                            (if letters? "letter" "key"))
          (gtk-widget-set-sensitive widget (and key (not (string? key))))
          (gtk-widget-set-tooltip-text widget (if (string? key) key #f))
          (set-css-class! widget "letter"
                          (and letters? (button-letter button)))
          (set-css-class! legend "lit"
                          (and (eq? shown-mode 'shifted)
                               (built? (button-key button #t))
                               (not (eq? key 'shift))))))

      (define (built? key) (not (string? key)))

      ;; Is this one of Ctrl+something or Alt+something?  Leave those
      ;; to GTK.
      (define (shortcut? state)
        (or (odd? (quotient state gdk-control-mask))
            (odd? (quotient state gdk-alt-mask))))

      ;; Returning #t tells GTK that we have dealt with the key.
      (define (key-pressed controller keyval keycode state)
        (let ((name (or (gdk-keyval-name keyval) "")))
          (cond ((get-property menu 'visible) #f) ; the menu wants its keys
                ((shortcut? state) #f)
                ((string=? name "f") (gtk-popover-popup menu) #t)
                ;; In "STO __", x means the X register.
                ((or (and (calc-asking? calc) (keyname->letter name))
                     (keyname->key name))
                 => (lambda (key) (press key) #t))
                (else #f))))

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
                                             (lambda ()
                                               (gtk-popover-popdown menu)
                                               (press name)))
                                (modulo place 4) (quotient place 4) 1 1)
               (set! loaded-names (cons name loaded-names)))))
         (calc-added-names calc))
        (show-hint))

      ;; An empty menu says so.
      (define (show-hint)
        (gtk-widget-set-visible hint (null? loaded-names))
        (gtk-widget-set-visible loaded-scroll (pair? loaded-names)))

      ;;; Building

      (define (build-screen)
        (let ((screen (gtk-box-new 'vertical 1))
              (top    (gtk-box-new 'horizontal 4)))
          (gtk-widget-add-css-class screen "screen")
          (gtk-box-append* top level-t annunciator)
          (gtk-box-append* screen top level-z level-y level-x)
          screen))

      ;; The key is looked up when you click, not now, because it
      ;; depends on SHIFT.
      (define (make-key button)
        (let* ((letter (button-letter button))
               (labels (make-label-stack
                        (button-label button #f)
                        (and letter
                             (string-upcase (symbol->string letter)))))
               (legend (make-legend button))
               (cell   (gtk-box-new 'vertical 1))
               (widget (make-button
                        ""
                        (symbol->string (button-style button))
                        (lambda ()
                          (let ((key (current-key button)))
                            (when (and key (built? key))
                              (press key)))))))
          (gtk-button-set-child widget labels)
          (gtk-box-append* cell legend widget)
          (set! keypad (cons (list button widget labels legend) keypad))
          cell))

      ;; The small print above a key: what it does after SHIFT.
      (define (make-legend button)
        (let* ((key    (button-key button #t))
               (legend (gtk-label-new (if (eq? key 'shift)
                                          " "
                                          (button-label button #t)))))
          (gtk-widget-add-css-class legend "legend")
          (gtk-widget-set-halign legend 'center)
          (unless (built? key)
            (gtk-widget-add-css-class legend "later")
            (gtk-widget-set-tooltip-text legend key))
          legend))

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
          (gtk-widget-set-margins loaded-grid 3)
          (gtk-scrolled-window-set-child loaded-scroll loaded-grid)
          (gtk-box-append* box
                           hint
                           loaded-scroll
                           (make-button "Load functions…" "load"
                                        (lambda ()
                                          (gtk-popover-popdown menu)
                                          (choose-file))))
          (show-hint)
          (gtk-popover-set-child menu box)
          (gtk-popover-set-has-arrow menu #f)
          (gtk-menu-button-set-label button "Functions")
          (set-property! button 'popover menu)
          button))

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
                           (build-menu)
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
