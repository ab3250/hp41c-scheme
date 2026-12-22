# Step 0.3: A calculator you can use

Run `make run`, then try:

```
> 3 4 +
> 2 *
> 1 0 /
> back
> quit
```

Words are separated by spaces. An empty line is ENTER. Type `help` for the list of functions.

## Three new libraries

| Library | Job |
|---|---|
| `(hp41 display)` | turns a number into readable text |
| `(hp41 calc)` | decides what each key does |
| `(hp41 terminal)` | turns typed words into keys, and shows the stack |

`calc` knows nothing about terminals. In step 0.4 the GTK window will send it the same keys, so
the calculator itself won't change.

## Two ideas

**The dispatch table.** `functions` in `hp41/calc.scm` is a list of pairs: a key's name, and a
procedure from stack to stack. Pressing a function key means looking up the name and calling
what you find. A new function is one new line, not another branch in a long `cond`.

**The state machine.** Typing a number has three states, and the same key can mean different
things in each:

| State | How we know | A digit | CHS | back |
|---|---|---|---|---|
| not typing | `calc-entry` is `#f` | starts a number | negates X | clears X |
| in the mantissa | `entry-exponent` is `#f` | adds to the mantissa | flips the number's sign | drops a digit |
| in the exponent | `entry-exponent` is text | adds to the exponent | flips the exponent's sign | drops a digit |

There is no variable called "state". The data already tells us, so the two can never disagree.

## Read the code in this order

1. **`calc-press`**, near the end of `hp41/calc.scm`. It is the front door: one key in, one new
   calculator out. An error keeps the old stack and adds a message.
2. **`press-key`**: is this key typing, or a function?
3. **`functions`**: the table.
4. **`press-entry-key`** and the `type-...` procedures: the state machine.
5. **`press-line`** in `hp41/terminal.scm`: words to keys.

## Two bugs the tests caught

- `2e50` was read as 0. The code padded the exponent to `050`, `string->hp` refused it, and an
  `or` quietly turned the refusal into zero. Lesson: a default value can hide a mistake.
- `9999e-97` said OUT OF RANGE. While you type, it is `9999e97` until the minus sign arrives.
  The range is now checked when the number is finished.

## Exercises

1. Add a `cube` function to the table. Which line can you copy?
2. Add `pi`. It takes nothing from the stack and pushes a number, so neither `one-number` nor
   `two-number` fits. What does?
3. Add `%`, using `stack-percent` from the step 0.2 exercises.

## Differences from the real calculator

- Every digit that matters is shown. The real one starts in FIX 4, which comes in step 0.6.
- In the terminal, a space ends a number, so `3 4 +` works without ENTER.

<sub>v0.3.0 · made by Claude AI</sub>
