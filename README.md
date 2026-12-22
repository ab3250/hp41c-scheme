# hp41c-scheme

An HP-41C style calculator in CHICKEN Scheme 5.4 and GTK 4, built one small step at a time.
The calculator is written in R7RS Scheme.
It imitates the calculator's behavior. It does not emulate the processor or use HP's ROMs.

**Version 0.7.1:** the full 35-key pad, with math functions, 100 storage registers, flags and
statistics, in a GTK 4 window or a terminal. Both can load your own functions.

![The calculator window](docs/window-0.7.png)

## Use it

```sh
chicken-install r7rs test   # once, if you don't have the eggs (may need root)
make test                   # build and run the tests
make window                 # the GTK window (needs the gtk4 egg)
make run                    # the same calculator in a terminal
make window FILES="examples/functions.txt examples/functions.scm"
make repl                   # try the Scheme code interactively
```

## Steps

- [x] [0.1 Numbers](docs/step-0.1.md)
- [x] [0.2 The stack](docs/step-0.2.md)
- [x] [0.3 Terminal calculator](docs/step-0.3.md)
- [x] [0.4 Your own functions, from text and Scheme files](docs/step-0.4.md)
- [x] [0.5 GTK 4 window](docs/step-0.5.md)
- [x] [0.6 The full keypad, SHIFT and math functions](docs/step-0.6.md)
- [x] [0.7 Registers, flags, statistics and display formats](docs/step-0.7.md)
- [ ] 0.8 USER, ALPHA, XEQ and ASN
- [ ] 0.9 Programs with tests, jumps and loops
- [ ] 1.0 Saved state and AppImage

<sub>v0.7.1 · made by Claude AI</sub>
