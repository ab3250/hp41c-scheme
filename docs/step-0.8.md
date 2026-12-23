# Step 0.8: Your own keyboard

Run any function by name, put functions on any key, and write text.

## Put a function on a key

Say you want `cube` on the LN key:

1. Load it: `make window FILES=examples/functions.txt`
2. Press `SHIFT ASN`
3. Press `ALPHA`, spell `CUBE`, press `ALPHA`. Or pick it from the **Functions** menu
4. Press `LN`. For the shifted key, press `SHIFT LN` instead

Now press `USER`. The key shows **cube** in gold, and `2 LN` gives 8. Press USER again and LN is
LN again. Any key will do, even the greyed-out ones, except USER, PRGM, ALPHA, SHIFT and ←.

To clear a key: `SHIFT ASN ALPHA ALPHA`, then the key.

## Run a function by name

`XEQ ALPHA CUBE ALPHA`. This reaches functions that have no key, such as MEAN, SDEV, CLRG and
ALL. On the PC keyboard, press `q`, type the name and press Enter.

## Write text

`ALPHA` turns the keys into letters. Press SHIFT first for digits and signs. Press ALPHA again to
stop. The text stays in the ALPHA register, up to 24 characters. These use it:

- `XEQ AVIEW` shows it
- `XEQ ARCL 0 1` adds register 01 to it, as displayed
- `XEQ CLA` clears it

| PC key | Does |
|---|---|
| `u` | USER |
| `a` | ALPHA. Then just type, and press Enter to stop |
| `q` | XEQ |

## In the terminal

```
> load examples/functions.txt
> asn cube ln
> user
USER> 2 ln
USER> xeq mean
USER> alpha Hello there
USER> aview
```

`asn "" ln` clears a key.

## Your own colors

```sh
cp examples/my-style.css .
```

Change the colors in your copy and run `make window` again. Git ignores that file, so a pull
never touches it.

## A key is a name

ASN has to remember a key. We could have used its row and column, but then the terminal could not
use it. Instead we use the name of what the key normally does, such as `ln`. That only works if no
two keys have the same name, so there is a test for it: "every key is different" in
`tests/keymap.scm`.

## What are we waiting for?

A key can now mean many things: a digit, a letter, the answer to STO, the key for ASN. The
calculator keeps one value, `calc-prompt`, that says what it is waiting for. It is one of four
record types, and `press-key` picks the right procedure for each:

```scheme
(cond ((prompt? waiting)    (press-answer c key))
      ((naming? waiting)    (press-name c key))
      ((assigning? waiting) (press-assign c key))
      ((writing? waiting)   (press-text c key))
      ...)
```

A record can only be one type, so the calculator can never be waiting for two things at once.

## Read the code in this order

1. **`press-key`** in `hp41/calc.scm`, then the four procedures above.
2. **`setup`**: loaded functions, USER mode and assignments, kept apart so no key can lose them.
3. **`keypad-mode`** and **`current-key`** in `hp41/window.scm`: the same question, asked by the
   window.

## Exercises

1. Put `sdev` on `Σ−` and `mean` on `Σ+`. Why is the second one a bad idea?
2. `cp examples/my-style.css .` and give the ENTER key a new color.
3. Add a function `len` that puts the length of the ALPHA text in X. Which table does it belong in?
   Hint: `machine-alpha`.

## Differences from the real calculator

- CATALOG opens the Functions menu.
- There is no ASTO yet: registers hold only numbers.
- Assignments are forgotten when you quit. Saving comes in step 1.0.

<sub>v0.8.0 · made by Claude AI</sub>
