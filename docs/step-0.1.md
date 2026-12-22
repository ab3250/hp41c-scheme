# Step 0.1: Numbers

Ordinary floating point works in binary, where 0.1 + 0.2 is not quite 0.3.
The HP-41C works in decimal and keeps ten digits, so we need our own number type.

## The idea

A number is two integers:

    value = mantissa * 10^(exponent - 9)

The mantissa always has exactly ten digits, or is 0. So 1.5 is `1500000000` and `0`.
Because each number has only one form, there is never a question of how it is stored.

## Read the code in this order

1. **`define-record-type hp`** makes a new type. `make-hp` is missing from the library's
   export list, so other code cannot build a badly formed number.
2. **`hp->exact`** turns our number into an ordinary Scheme number. Scheme has exact
   fractions of any size, so `1/3` is really one third.
3. **`exact->hp`** goes the other way. It finds the exponent, scales to ten digits and rounds.
   This is the only place where anything is rounded.
4. **`lift`** takes a Scheme operation such as `+` and returns the calculator version.
   That is why `hp+`, `hp-` and `hp*` are one line each.
5. **`fail`** raises an `hp-error` record holding the text the real display would show.
   `guard` catches it; see `error-from` in `tests/run.scm`.
6. **`number-syntax?`** checks text by walking a position through it, one small helper per part.

## R7RS

The file is a standard R7RS library:

```scheme
(define-library (hp41 number)
  (export ...)
  (import (scheme base) ...)
  (begin ...))
```

- A library name is a list, so users write `(import (hp41 number))`.
- CHICKEN needs the `r7rs` egg for this. The Makefile loads it with `-R r7rs`.
- CHICKEN looks for `(hp41 number)` in a file called `hp41.number.so`.
- `cond-expand` holds the one CHICKEN-only part, which makes numbers print readably in the REPL.
- Eggs are imported by name in the same way: `(import (gtk4))`.

## Try it

Run `make repl`, then:

```scheme
(define one   (string->hp "1"))
(define three (string->hp "3"))
(hp/ one three)               ; #<hp 3.333333333e-1>
(hp* (hp/ one three) three)   ; #<hp 9.999999999e-1>
(= (+ .1 .2) .3)              ; plain Scheme floats: #f
(hp=? (hp+ (string->hp ".1") (string->hp ".2"))
      (string->hp ".3"))       ; ours: #t
(hp/ one (string->hp "0"))    ; DATA ERROR
```

CHICKEN prints some `Note: re-importing` lines when it starts. They are harmless.

The second answer is not 1, and that is correct: the 1/3 was rounded to ten digits first.

## Exercises

1. Write `hp-negate`, the CHS key, yourself. What should happen to zero?
   (It was added to the library in step 0.2, so you can compare.)
2. Add `hp-sqrt`. A negative number is a `DATA ERROR`.
   Hint: `exact-integer-sqrt` returns two values, a whole root and a remainder. Scale the number
   up by an even power of ten first so that the whole root has more than ten digits.
3. Change `round-half-up` to use `round` instead. Which tests fail, and why?

## Known difference

We round every exact result once. The real machine carries a few extra digits inside,
so a last digit could differ in rare cases.

<sub>v0.2.0 · made by Claude AI</sub>
