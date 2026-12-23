# Step 0.5: The window

Install the gtk4 egg once, if you haven't, then start the calculator:

```sh
git clone https://github.com/ab3250/gtk4-egg /tmp/gtk4-egg
(cd /tmp/gtk4-egg && chicken-install -s)
make window
make window FILES="examples/functions.txt examples/functions.scm"
```

Click the buttons or use the PC keyboard:

| PC key | Calculator | PC key | Calculator |
|---|---|---|---|
| Enter | ENTER | `e` | EEX |
| Backspace | back | `n` | CHS (negate) |
| Delete | CLx | `x` | X<>Y |
| `+ - * /` | arithmetic | `l` | LASTx |
| Down, Up | roll down, roll up | digits, `.` | digits, `.` |

The **Functions** button (or `f`) opens a menu of the functions you have loaded. **Load
functions...** at the bottom of the menu opens a text or Scheme function file.

## One variable

This page describes the first window. Step 0.6 gave it more keys.

Everything so far has been values that never change. A window has to remember something
between clicks, so it owns one variable, `calc`. Every button does the same two things:

```scheme
(define (press key)
  (set! calc (calc-press calc key))
  (show-calc))
```

`(hp41 calc)` was written before there was a window, and its key handling did not change for it.

## Callbacks

`(gtk-button "7" procedure)` does not call your procedure. It hands it to GTK, which calls it
when somebody clicks. `gtk-run` starts GTK's loop, which waits for clicks and keys and calls
the right procedure for each. Your program no longer decides what happens next: the user does.

Each button gets `(lambda () (press (button-key button)))`. The lambda remembers its own
`button`, even though the loop that made it finished long ago. This is a **closure**.

## Read the code in this order

1. **`button-rows`** in `hp41/keymap.scm`: the whole keypad as data.
2. **`press`** and **`show-calc`** in `hp41/window.scm`.
3. **`build-keys`**: turns the data into buttons.
4. **`key-pressed`**: the PC keyboard. Returning `#t` tells GTK the key is dealt with.
5. **`style-sheet`**: the colors and sizes, written in CSS.

## Exercises

1. Change a color in `style-sheet`, then run `make window` again.
2. Make the `c` key on the PC keyboard run CLST. It is one new pair in `key-names`.
3. Swap two buttons by editing only `hp41/keymap.scm`.

<sub>v0.7.3 · made by Claude AI</sub>
