# Step 0.2: The stack

An RPN calculator has no `=` key and no brackets. It has four levels, T, Z, Y and X,
and you see X. Numbers go in at the bottom, and functions use them up from the bottom.

## The rules

| Key | What happens | Lift afterwards | Saves LASTx |
|---|---|---|---|
| a number | lift on: all move up. Lift off: replaces X | on | no |
| ENTER | all move up, X is copied into Y | **off** | no |
| CLX | X becomes 0 | **off** | no |
| `+ - * /` | uses Y and X, the stack drops, T is copied into Z | on | **yes** |
| 1/X and friends | replaces X | on | **yes** |
| CHS | flips the sign of X | on | no |
| X<>Y, RDN, R^, CLST | rearrange or clear the levels | on | no |
| LASTX | brings back the saved X, as if you keyed it in | on | no |

**Stack lift** is the clever part. After `3 ENTER`, both X and Y hold 3. Lift is off, so keying
in 4 replaces the 3 in X. After `+`, lift is on, so the next number pushes your result up
and keeps it safe.

## A stack never changes

`stack-push` does not alter the stack you give it. It returns a new one. This buys us two things:

- **Errors are free.** If `7 / 0` fails, no new stack is made and the old one is still there,
  which is just what the real calculator does. There is no undo code anywhere.
- **Tests are easy.** Each test starts from the same `full` stack without any resetting.

## Read the code in this order

1. **`define-record-type stack`**: four levels, LASTx and the lift flag.
2. **`with-levels`**: the common case, where lift goes on and LASTx stays. Any function that calls
   `make-stack` directly is doing something different, so look for what.
3. **`stack-push`**: the lift rule, in one `if`.
4. **`stack-apply-1`** and **`stack-apply-2`**: these take the operation as an argument. All later
   functions, such as SIN, LOG and SQRT, will go through them without touching the stack code.
5. **`press`** in `tests/stack.scm`: lets a test read like a list of key presses.

## Try it

Run `make repl`, then work out 8 - 5:

```scheme
(define s empty-stack)
(set! s (stack-push s (string->hp "8")))
(set! s (stack-enter s))
s                                  ; 8 is in X and Y, no-lift
(set! s (stack-push s (string->hp "5")))
(set! s (stack-apply-2 s hp-))
s                                  ; X is 3, LASTx is 5
(stack-recall-last-x s)            ; 5 in X, 3 in Y
(stack-change-sign s)              ; X is -3
s                                  ; still 3: s itself did not change
```

## Exercises

1. Write `stack-roll-up`, the R^ function, yourself. It is RDN backwards: X moves to Y, Y to Z,
   Z to T, and T comes round to X. (It was added in step 0.3, so you can compare.)
2. Add `stack-percent`. The % key works out Y * X / 100, puts it in X and saves LASTx, but
   it **keeps Y**, so `50 ENTER 10 %` leaves 5 in X and 50 in Y. Why can't you use `stack-apply-2`?
3. Put 1.05 in all four levels and press `*` a few times. What is this useful for?

<sub>v0.3.0 · made by Claude AI</sub>
