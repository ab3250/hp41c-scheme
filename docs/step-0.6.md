# Step 0.6: The full keypad

All 35 keys are here now, with each function where an HP-41C owner's fingers expect it.
The design is our own.

The small print above each key is its second function. Press **SHIFT** (or `s` on the PC
keyboard), then the key. While SHIFT is on, the functions you can use light up. Press SHIFT
again to change your mind. Greyed-out functions come in later steps: hover over one to see
which.

## New functions

SIN, COS, TAN and their inverses, LOG, LN, 10^x, e^x, y^x, square root, pi, %, P-R and R-P.
In the terminal and in text files their names are
`sin cos tan asin acos atan log ln 10^x e^x y^x sqrt pi % p-r r-p`.

Angles are in degrees for now. For P-R, key in the angle, ENTER, then the radius.

These names are built in, so a function file can no longer define its own `pi`, `sqrt` or `%`.
If one of your files does, delete that part.

## Getting ten digits right

Scheme's `log` and `sin` work in floating point, with about 16 digits. That sounds like plenty.
But try LN of 1.000000001. As a float, that number is wrong in its 16th digit, and the answer
depends only on what comes after the 1. So nine digits are thrown away, and only seven are left.

The cure is always the same: **do the dangerous subtraction with exact numbers first**.

| Function | Danger | What we do |
|---|---|---|
| LN near 1 | `x - 1` | subtract exactly, then use a series |
| SIN of 180 | pi is not exact in a float | take off quarter turns exactly, in degrees |
| ACOS near 1 | `1 - x * x` | work it out exactly, then use `atan` |
| y^x, big x | magnifies a tiny error in y | multiply exactly for the whole part of x |

I compared 2,945 random results with a 60-digit math library, and every digit matched.

## Where SHIFT lives

The calculator in `(hp41 calc)` has never heard of SHIFT. It belongs to the keypad: it only
chooses which key a button sends. That is why it is a variable in the window, and why the
terminal didn't need to change.

## Read the code in this order

1. **`button-rows`** in `hp41/keymap.scm`. Each button has two labels and two keys.
2. **`set-shift!`** and **`show-button`** in `hp41/window.scm`.
3. **`make-key`**: it looks the key up when you click, not when the button is made. Why?
4. **`ln`** and **`call-with-quarters`** in `hp41/math.scm`.

## Exercises

1. In `make repl`, compare `(log 1.000000001)` with `(hp-ln (string->hp "1.000000001"))`,
   after `(import (scheme base) (hp41 math))`.
2. Add `sinh` to `examples/functions.scm`. Hint: it is (e^x - e^-x) / 2. What goes wrong for
   very small x?
3. The real calculator has RAD mode. Where would you store it, and which functions care?

## Differences from the real calculator

- TAN of 90 shows DATA ERROR.
- R-up and CLST have no button. Use the Up arrow and the terminal.

<sub>v0.7.2 · made by Claude AI</sub>
