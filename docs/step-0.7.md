# Step 0.7: Memory

The calculator can now remember more than the stack: 100 storage registers, flags, and how you
like your numbers shown.

## On the keypad

| Press | Result |
|---|---|
| `5 STO 0 1` | puts 5 in register 01 |
| `RCL 0 1` | brings it back |
| `3 STO + 0 1` | adds 3 to register 01. Also `−`, `×` and `÷` |
| `RCL . Y` | brings back a stack register: X, Y, Z, T or L (LASTx) |
| `SHIFT FIX 2` | shows two decimals. SCI and ENG work the same way |
| `SHIFT VIEW 0 1` | looks at register 01 without touching the stack |
| `SHIFT SF 0 5`, `CF`, `FS?` | sets, clears and tests flag 05 |
| `y ENTER x Σ+` | adds a point to the statistics |

After STO the display shows `STO __` and waits. ← takes back a digit, or cancels.
On the PC keyboard, `m` is STO (memory) and `r` is RCL.

## In the terminal and in text files

`5 sto 1`, `rcl 1`, `3 sto + 1`, `rcl y`, `fix 2`, `sf 5`, `view 1`. These have no button,
but since step 0.8 you can run them with XEQ:

- `clrg` clears every register, and `fc?` asks if a flag is clear
- `mean` and `sdev` give the average and standard deviation. X gets the answer for x, Y for y
- `all` shows every digit that matters

The sums are kept in registers 11 to 16, as on the real calculator, so avoid storing there
if you use Σ+.

## A bigger box

Until now, a function took a stack and returned a stack. STO cannot work like that: it has to
change something outside the stack. So there is a new type, the **machine**, which holds the
stack, the registers, the flags and the display format.

Did we have to rewrite SIN, `+` and the other stack functions? No. This changes any of them
into a function on machines:

```scheme
(define (on-stack function)
  (lambda (m) (with-stack m (function (machine-stack m)))))
```

It takes a function and returns a new one. Your own Scheme files go through it too, so they
work exactly as before.

## A key that waits

STO needs an answer before it can do anything. The calculator now has three moods: typing a
number, asking a question, or at rest. `calc-prompt` holds the question and the digits so far.
Nothing changes in the machine until the answer is complete, so cancelling is free.

## Read the code in this order

1. **`define-record-type machine`** in `hp41/machine.scm`, then `on-stack`.
2. **`asking-functions`** in `hp41/functions.scm`: the table of functions that ask.
3. **`press-answer`** in `hp41/calc.scm`: a second state machine.
4. **`show-fix`** in `hp41/display.scm`: more rules than you might expect.

## Exercises

1. Write a text file with a function `tax` that multiplies by whatever is in register 01.
   Store 1.07 there and try it.
2. Add `dse1`, which takes 1 away from register 00. Which table does it belong in?
3. `set-flag` copies all 56 flags to change one. Why is that fine here? When would it not be?

## Differences from the real calculator

- There are always 100 registers, with no SIZE to set, and no indirect addressing yet.
- Flags 28 (point or comma) and 29 (separate thousands) work. Others are just switches for you.
- Everything is forgotten when you quit. Saving comes in step 1.0.

<sub>v0.8.0 · made by Claude AI</sub>
