# hp41c-scheme

An HP-41C style calculator in CHICKEN Scheme 5.4 and GTK 4, built one small step at a time.
The calculator is written in R7RS Scheme.
It imitates the calculator's behavior. It does not emulate the processor or use HP's ROMs.

**Version 1.2.0:** a programmable calculator with the full keypad, in a GTK 4 window or a
terminal. It remembers everything when you quit. Write programs on the keypad or in a file, add functions in Scheme, and put them on
any key.

![The calculator window](docs/window-0.9.png)

## Use it

```sh
chicken-install r7rs test   # once, if you don't have the eggs (may need root)
make test                   # build and run the tests
make window                 # the GTK window (needs the gtk4 egg, see below)
make run                    # the same calculator in a terminal
make window FILES="examples/functions.txt examples/functions.scm"
make program                # build an ordinary program, ./hp41c
sudo make install           # and put it in /usr/local
make executable             # pack everything into one file, an AppImage
make repl                   # try the Scheme code interactively
```

Your programs, functions, settings and colors are kept in `~/.config/hp41c-scheme`. For another
folder, use `--dir folder` or set the environment variable `HP41C_DIR`.

The window needs version 1.3 or later of the
[gtk4 egg](https://github.com/ab3250/gtk4-egg).

## Steps

- [x] [0.1 Numbers](docs/step-0.1.md)
- [x] [0.2 The stack](docs/step-0.2.md)
- [x] [0.3 Terminal calculator](docs/step-0.3.md)
- [x] [0.4 Your own functions, from text and Scheme files](docs/step-0.4.md)
- [x] [0.5 GTK 4 window](docs/step-0.5.md)
- [x] [0.6 The full keypad, SHIFT and math functions](docs/step-0.6.md)
- [x] [0.7 Registers, flags, statistics and display formats](docs/step-0.7.md)
- [x] [0.8 USER, ALPHA, XEQ and ASN](docs/step-0.8.md)
- [x] [0.9 Programs with tests, jumps and loops](docs/step-0.9.md)
- [x] [1.0 Remember everything](docs/step-1.0.md)
- [x] [1.1 A finished program](docs/step-1.1.md)

<sub>v1.2.0 · made by Claude AI</sub>
