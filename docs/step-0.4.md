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

A function can use any function above it in the file, or from a file loaded earlier.
Tests, jumps and loops come in step 0.9.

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

A file with a mistake adds nothing at all. Fix it and `load` it again. New versions replace
old ones, but functions that already used the old version keep it until they are reloaded.

## Read the code in this order

1. **`calc-add-function`** in `hp41/calc.scm`. The calculator now carries a list of added
   functions. As always, you get a new calculator back.
2. **`words->steps`** and **`steps->function`** in `hp41/keystrokes.scm`. This is a tiny compiler.
   Each word becomes a procedure, and a list of procedures becomes one procedure.
3. **`add-one-number`** in `hp41/user.scm`, and `explain-errors`, which wraps your code.
4. **`load-functions`** in `hp41/loader.scm` ties them together.

Built-in, keystroke and Scheme functions all end up as the same kind of procedure: from
stack to stack at this step, and from machine to machine since step 0.7. That is why they can use each other, and why nothing else had to change.

## Exercises

1. Write a text file with a function that adds 7% sales tax.
2. `cuberoot` in `examples/functions.scm` treats negative numbers separately. Take that part out
   and try `-8 cuberoot`. What happens, and why?
3. Text functions cannot call themselves. Why would that be useless without tests and jumps?

<sub>v0.7.4 · made by Claude AI</sub>
