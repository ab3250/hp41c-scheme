# gtk4 — GTK 4 bindings for CHICKEN Scheme 5

Version 1.3

## Requirements

- CHICKEN 5.x
- GTK 4.12 or newer, with development files and `pkg-config`
  (on Gentoo: `gui-libs/gtk:4`, which installs the headers)

## Install

From this folder:

    chicken-install -s        # -s runs the install step through sudo

or as root, `chicken-install`. To check it:

    csi -e '(import gtk4) (print "gtk4 ok")'

To remove it later: `chicken-uninstall gtk4`.

## Use

    (import gtk4)

    (gtk-run "org.example.Hello"
             (lambda (app)
               (let ((w (gtk-application-window-new app)))
                 (gtk-window-set-title w "Hello")
                 (gtk-window-set-child w (gtk-button "Quit" (lambda () (gtk-window-destroy w))))
                 (gtk-window-present w))))

A program that uses the egg is compiled as usual (`csc prog.scm`). It only
needs GTK's flags (`-C "$(pkg-config --cflags gtk4)" -L "$(pkg-config --libs gtk4)"`)
if it declares foreign functions of its own.

## Design

- Objects are plain pointers; NULL is `#f`.
- `g-signal-connect` works for any signal of any GObject. The handler gets the
  emitting object followed by the signal's arguments, and its result becomes
  the signal's return value.
- `set-property!`, `get-property` and `g-object-new` cover anything that isn't
  wrapped explicitly. Enum and flag properties take their nick as a string.
- Errors inside callbacks are printed and never unwind through GTK.

## Changes

**1.3**: `gdk-beep`, `gdk-keyval-to-unicode`, `gtk-clipboard-set-text`,
`gtk-clipboard-get-text`, and style sheets that can be replaced while the program
runs: `gtk-style-sheet-new` and `gtk-style-sheet-load!`.

**1.2**: File dialogs (`gtk-file-open`, `gtk-file-save`, `gtk-folder-select`)
take an `initial-folder:` option, the folder the dialog opens in. Anything
written for 1.1 still works.

**1.1**: Only additions; anything written for 1.0 still works.
- Popovers: `gtk-popover-new`, `-set-child`, `-popup`, `-popdown`, `-present`,
  `-set-has-arrow`, `-set-pointing-to`
- Widget tree: `gtk-widget-set-parent`, `gtk-widget-unparent`,
  `gtk-widget-get-last-child`, `gtk-widget-set-focusable`, `gtk-root-get-focus`
- `gtk-widget-get-color` returns the theme's text colour as `(r g b a)`
- Input: `gtk-gesture-single-get-current-button`, `gtk-event-controller-get-widget`,
  `gtk-event-controller-set-propagation-phase` (`'capture` etc.),
  `gdk-key-base-keyval` (Shift+1 → the keyval of "1")
- Cairo: `cairo-text-extents`, `cairo-set-dash`
- `gtk-drop-down-set-strings`
- Files: a `filters:` option for `gtk-file-open` and `gtk-file-save`, and
  `gtk-add-file-drop` for drag-and-drop

**1.0**: First release.
