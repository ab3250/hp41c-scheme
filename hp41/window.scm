;;;; hp41/window.scm -- the GTK 4 window
;;;; hp41c-scheme v0.5.0 -- made by Claude AI
;;;
;;; The window owns one variable, `calc`.  A click or a key press
;;; replaces it with the next calculator and redraws the display.
;;; All the calculating happens in (hp41 calc), just as for the terminal.

(define-library (hp41 window)

  (export run-window)

  (import (scheme base)
          (gtk4)
          (only (chicken process-context) current-directory)
          (hp41 stack)
          (hp41 display)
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
      .screen .x     { font-size: 23px; font-weight: bold; }

      .status { color: #d9a441; font-size: 12px; }

      window.calculator button {
        background: #3b3531; color: #f3eee6;
        border: 1px solid #0f0d0c; border-radius: 5px;
        box-shadow: none; text-shadow: none;
        min-height: 34px; min-width: 58px; padding: 0 4px;
        font-size: 15px;
      }
      window.calculator button:hover  { background: #4d4640; }
      window.calculator button:active { background: #6a6058; }
      window.calculator button:focus-visible { outline: 2px solid #d9a441; }

      window.calculator button.digit {
        background: #57504a; font-size: 18px; font-weight: bold;
      }
      window.calculator button.operator {
        background: #6b5a33; font-size: 18px; font-weight: bold;
      }
      window.calculator button.enter { background: #d9a441; color: #1b1815; }
      window.calculator button.loaded { color: #f0c573; }
      window.calculator button.digit:hover,
      window.calculator button.operator:hover { background: #7d7263; }
      window.calculator button.enter:hover { background: #ebbd66; }")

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

    (define (make-grid)
      (let ((grid (gtk-grid-new)))
        (gtk-grid-set-row-spacing grid 7)
        (gtk-grid-set-column-spacing grid 7)
        (gtk-grid-set-column-homogeneous grid #t)
        grid))

    ;;; --- The window --------------------------------------------------

    ;; files: names of function files to load before starting
    (define (run-window files)
      (gtk-run "io.github.ab3250.hp41c-scheme"
               (lambda (app) (open-window app files))))

    (define (open-window app files)
      (define calc new-calc)            ; the only thing that changes

      (define window (gtk-application-window-new app))
      (define level-t (make-label "level" 0.0))
      (define level-z (make-label "level" 0.0))
      (define level-y (make-label "level" 0.0))
      (define level-x (make-label "x" 1.0))
      (define status  (make-label "status" 0.0))
      (define loaded-grid (make-grid))
      (define loaded-names '())         ; functions that have a button

      ;;; Showing

      (define (show-calc)
        (let ((stack (calc-stack calc)))
          (define (show-level label name value)
            (gtk-label-set-text
             label (string-append name "  " (hp->display value))))
          (show-level level-t "T" (stack-t stack))
          (show-level level-z "Z" (stack-z stack))
          (show-level level-y "Y" (stack-y stack))
          (gtk-label-set-text level-x (calc-display calc))
          ;; A long message is cut short: hover to read all of it.
          (gtk-widget-set-tooltip-text level-x (calc-message calc))))

      ;;; Pressing

      (define (press key)
        (set! calc (calc-press calc key))
        (show-calc))

      ;; Is this one of Ctrl+something or Alt+something?  Leave those
      ;; to GTK.
      (define (shortcut? state)
        (not (zero? (modulo (+ (quotient state gdk-control-mask)
                               (quotient state gdk-alt-mask))
                            2))))

      ;; Returning #t tells GTK that we have dealt with the key.
      (define (key-pressed controller keyval keycode state)
        (let ((key (and (not (shortcut? state))
                        (keyname->key (or (gdk-keyval-name keyval) "")))))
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

      (define (build-keys)
        (let ((grid (make-grid)))
          (let loop-rows ((rows button-rows) (row 0))
            (unless (null? rows)
              (let loop-buttons ((buttons (car rows)) (column 0))
                (unless (null? buttons)
                  (let* ((button (car buttons))
                         (width  (button-width button)))
                    (gtk-grid-attach
                     grid
                     (make-button (button-label button)
                                  (symbol->string (button-style button))
                                  (lambda () (press (button-key button))))
                     column row width 1)
                    (loop-buttons (cdr buttons) (+ column width)))))
              (loop-rows (cdr rows) (+ row 1))))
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
