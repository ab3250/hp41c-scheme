# Step 0.9: Programs

The calculator can now follow instructions by itself: decide, repeat, ask you things and stop.

## Write one on the keypad

This one turns inches into centimeters:

| Press | You see |
|---|---|
| `PRGM` | `00 NEW PROGRAM` |
| `SHIFT LBL ALPHA C M ALPHA` | `01 LBL CM` |
| `2 . 5 4` | `02 2.54_` |
| `×` | `03 *` |
| `PRGM` | back to normal |

Now `12 XEQ ALPHA CM ALPHA` gives 30.48. It is in the **Functions** menu too, and you can put it
on a key with ASN.

To change a program: `SHIFT GTO ALPHA CM ALPHA`, then `PRGM`. `SST` and `SHIFT BST` move down and
up. New steps go in after the line you see, and `←` deletes it. `SHIFT GTO . .` starts another
program. `XEQ ALPHA CLP ALPHA`, then a name, deletes a whole one.

**Save your work.** Programs are forgotten when you quit. Use **Save programs...** in the
Functions menu, or `save my.txt` in the terminal. Load the file next time.

## The new steps

| Step | What it does |
|---|---|
| `LBL 05` | a place to jump to |
| `GTO 05` | jump there |
| `XEQ 05` | go there, and come back at `RTN` or `END` |
| `x=y?` and friends | **do if true**: if the answer is no, skip the next step |
| `DSE 00` | take 1 from register 00, and skip the next step when it gets to 0 |
| `ISG 01` | count up in register 01, and skip when past the end. 1.010 counts 1 to 10 |
| `R/S` | stop. Press R/S to go on |
| `PSE` | show X for a second |
| `PROMPT` | show the ALPHA text and stop |
| text in ALPHA mode | puts it in the ALPHA register |

There are more questions without a key: `x!=y? x<y? x!=0? x<0? x<=0? x>0?`. New functions:
`int`, `frc`, `abs` and `mod`.

`R/S` stops a running program. On the PC keyboard: Space is R/S, `w` is PRGM, `g` is GTO, and
Page Down and Page Up are SST and BST. In the terminal, Ctrl-C stops a program.

## A loop, line by line

This adds up 1 + 2 + ... + x. It is in `examples/programs.txt`.

```
lbl sumto
  sto 00          # the counter
  0               # the sum so far
  lbl 01
    rcl 00 +      # add the counter to the sum
    dse 00        # one less.  At 0, skip the next step
    gto 01        # round again
end
```

## A program is data

In step 0.4 each function in a text file was turned into a Scheme procedure. That was short and
fast, but a procedure is a closed box: you can only run it. Now a program is a **vector of
steps**, and each step is a small record. The same data can be run, shown, edited and saved.

Every key makes a step, and one procedure decides what happens to it:

```scheme
(define (perform c step)
  (if (calc-editing? c)
      (with-memory (rest c) (insert-step (calc-memory c) step))
      (do-now c step)))
```

That is nearly all there is to PRGM mode.

## A program that may never end

`lbl 01 gto 01` runs for ever. If the window waited for it, everything would freeze, R/S
included. So `calc-tick` runs only a few steps and returns a calculator that is still running.
The window calls it from a timer, and GTK gets a turn in between.

This is easy because the calculator is one value. A half-finished program is not a special
thing: it is just another calculator.

## Read the code in this order

1. **`step`** and **`memory`** in `hp41/program.scm`.
2. **`perform`**, **`run-step`** and **`run-one`** in `hp41/calc.scm`.
3. **`go-on`** in the same file: "do if true" in three lines.
4. **`carry-on`** in `hp41/window.scm`: the timer.
5. **`examples/programs.txt`**: sums, primes, a countdown and a loan.

## Exercises

1. Write a program for the factorial of x. Start from `sumto`: what must change?
2. Load `examples/programs.txt`, step through `sumto` with SST, and watch the stack.
3. Write `max`, which leaves the larger of X and Y. Hint: `x<=y?` and `x<>y`.

## Differences from the real calculator

- An error stops the program at the line that caused it, as on the real one. Flag 25, which
  ignores one error, does nothing yet.
- Programs can call each other 1,000 deep, not 6.
- A program has one name, on its first line. There is no limit on its size.
- BEEP rings the bell of the terminal you started from, and flashes the display.

<sub>v0.9.0 · made by Claude AI</sub>
