# Step 1.0: Remember everything

Quit the calculator and start it again: the stack, registers, flags, programs and key assignments
are all still there.

## First, update the gtk4 egg

```sh
git clone https://github.com/ab3250/gtk4-egg /tmp/gtk4-egg
(cd /tmp/gtk4-egg && chicken-install -s)
make window
```

Version 1.3 only adds things, so your other programs keep working.

## The folder

Everything is kept in `~/.config/hp41c-scheme`:

| Name | What it is |
|---|---|
| `functions/` | your `.txt` and `.scm` files. All of them are loaded at every start |
| `state` | the calculator as you left it |
| `settings` | the switches under **Functions, Settings...** |
| `my-style.css` | your colors, if you make one |

To use the example programs every time:

```sh
cp examples/*.txt examples/*.scm ~/.config/hp41c-scheme/functions/
```

**A `.scm` file can do anything on your computer, and these run at every start.** Only put files
there that you trust.

To keep everything in another folder, for example on a USB stick or for a second calculator:

```sh
make window DIR=/media/stick/calc
csi -R r7rs -s window.scm --dir /media/stick/calc     # the same thing
```

An environment variable does the same, for every way of starting the calculator:

```sh
export HP41C_DIR=$HOME/calc       # in ~/.bashrc, to make it permanent
```

If you use both, `--dir` wins.

## What is remembered

- The window saves every few seconds and when you close it. The terminal saves after every line.
- Programs you typed are remembered. Programs from the functions folder are not saved twice: when
  you edit such a file, the new version counts. If you change one of them on the keypad, your
  change wins until you delete it with CLP.
- Functions from a `.scm` file somewhere else are gone at the next start. Copy the file to
  `functions/` to keep them.

## Also new in the window

- `Ctrl+C` copies X with all its digits. `Ctrl+V` pastes a number, even `$1,234.50`.
- `Ctrl+Q` quits.
- Save a change to `my-style.css` and the colors change at once. A mistake shows below the keypad,
  with its line number. Start with
  `cp examples/my-style.css ~/.config/hp41c-scheme/`
- BEEP uses the desktop's own beep.

## Saving is easy when everything is data

`state` is one list:

```scheme
(hp41c-state
 (version 1)
 (stack "7.770000000e2" ...)
 (registers (7 "4.200000000e1"))
 (programs ((lbl cm) (number "2.54") (call *)))
 ...)
```

`write` turns a list into text and `read` turns it back, so there is no file format to invent.
`read` only builds the list and never runs it, so a damaged or nasty state file can do no harm.

Programs could not have been saved like this in step 0.4, when each one was a compiled procedure.

## Never lose a good file

`write-file` in `hp41/store.scm` writes to `state.new` and then renames it to `state`. A rename
happens all at once. If the power fails halfway, you have the old file or the new one, never half
of one.

If `state` can't be read anyway, it is renamed to `state.bad` and you start fresh, with a message.

## Read the code in this order

1. **`calc->data`** and **`data->calc`** in `hp41/state.scm`.
2. **`open-store`** in `hp41/store.scm`: what happens at the start.
3. **`load-function-folder`**: files may need each other, so it tries again the ones that fail.
4. **`parse-arguments`**: the command line.
5. **`save-now`** and **`watch-style`** in `hp41/window.scm`.

## Exercises

1. Look at your `state` file after storing something in register 05.
2. Quit, change a number in `state` with an editor, and start again.
3. What would go wrong if two windows used the same folder at once? See how `run-with` in
   `hp41/window.scm` prevents that. Does anything prevent it for the terminal?

<sub>v1.2.0 · made by Claude AI</sub>
