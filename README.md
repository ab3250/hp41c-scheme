# hp41c-scheme

An HP-41C style calculator in CHICKEN Scheme 5.4 and GTK 4, built one small step at a time.
The calculator is written in R7RS Scheme.
It imitates the calculator's behavior. It does not emulate the processor or use HP's ROMs.

**Version 0.4.0:** a terminal calculator that loads your own functions.

## Use it

```sh
chicken-install r7rs test   # once, if you don't have the eggs (may need root)
make test                   # build and run the tests
make run                    # use the calculator
make run FILES="examples/functions.txt examples/functions.scm"
make repl                   # try the Scheme code interactively
```

## Steps

- [x] [0.1 Numbers](docs/step-0.1.md)
- [x] [0.2 The stack](docs/step-0.2.md)
- [x] [0.3 Terminal calculator](docs/step-0.3.md)
- [x] [0.4 Your own functions, from text and Scheme files](docs/step-0.4.md)
- [ ] 0.5 GTK 4 window and display
- [ ] 0.6 Keyboard, SHIFT, USER and ALPHA
- [ ] 0.7 Registers, flags and display formats
- [ ] 0.8 Programs with tests, jumps and loops
- [ ] 0.9 Saved state and AppImage

<sub>v0.4.0 · made by Claude AI</sub>
