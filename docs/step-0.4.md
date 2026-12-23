# Step 0.4: Your own functions

You can add functions in two ways, and load them while the calculator is running.

```
> load examples/functions.txt
> load examples/functions.scm
> 2 cube
> 3 4 hypot
```

To load them every time you start:

```sh
make run FILES="examples/functions.txt examples/functions.scm"
```

## As key presses, in a text file

Write what you would press. Any file whose name does not end in `.scm` is read this way.

```
lbl cube          # everything after a # is a comment
  enter enter * *
end
```

Functions can use each other, in any order. They can also have tests, jumps and loops: see
[step 0.9](step-0.9.md).

## In Scheme, in a .scm file

```scheme
(import (scheme base) (scheme inexact) (hp41 user))

(add-constant   'phi   (/ (+ 1 (sqrt 5)) 2))
(add-one-number 'cube  (lambda (x) (* x x x)))
(add-two-number 'hypot (lambda (y x) (sqrt (+ (* y y) (* x x)))))
```

Your procedure gets ordinary Scheme numbers and returns one. The calculator rounds the
result to ten digits, moves the stack and saves LASTx. You can use loops, `if`, other
procedures and any egg.

`pi` is ready to use in your code, because `(hp41 user)` provides it:

```scheme
(add-one-number 'ball (lambda (r) (* 4/3 pi r r r)))
```

For full control, `add-stack-function` hands you the whole stack. See `more` in
`examples/functions.scm`.

**A .scm file is a program.** It can do anything you can do on your computer, so only load
ones you trust. Text files can only press calculator keys.

## When something is wrong

| Mistake | What you see |
|---|---|
| a misspelt key in a text file | `Could not load ...: unknown word: entre` |
| a forgotten `end` | `Could not load ...: missing end after lbl: a` |
| using a built-in name | `Could not load ...: name is built in: enter` |
| a mistake inside a Scheme function | `f: unbound variable: nosuch`, when you use it |

A file with a mistake adds nothing at all. Fix it and `load` it again: the new version replaces
the old one.

## Read the code in this order

1. **`calc-add-function`** in `hp41/calc.scm`. The calculator now carries a list of added
   functions. As always, you get a new calculator back.
2. **`read-programs`** in `hp41/program.scm`, which turns words into steps. (At this step each
   function was compiled into one procedure. Step 0.9 explains why that changed.)
3. **`add-one-number`** in `hp41/user.scm`, and `explain-errors`, which wraps your code.
4. **`load-functions`** in `hp41/loader.scm` ties them together.

Built-in and Scheme functions end up as the same kind of procedure, and that is why they can be
used in the same places.

## Exercises

1. Write a text file with a function that adds 7% sales tax.
2. `cuberoot` in `examples/functions.scm` treats negative numbers separately. Take that part out
   and try `-8 cuberoot`. What happens, and why?
3. What happens if a text function calls itself, with no test to stop it? Try it.

<sub>v0.9.0 · made by Claude AI</sub>
