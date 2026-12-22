# hp41c-scheme

An HP-41C style calculator in CHICKEN Scheme 5.4 and GTK 4, built one small step at a time.
The calculator is written in R7RS Scheme.
It imitates the calculator's behavior. It does not emulate the processor or use HP's ROMs.

**Version 0.3.0:** a working calculator for the terminal.

## Use it

```sh
chicken-install r7rs test   # once, if you don't have the eggs (may need root)
make test                   # build and run the tests
make run                    # use the calculator
make repl                   # try the Scheme code interactively
```

## Steps

- [x] [0.1 Numbers](docs/step-0.1.md)
- [x] [0.2 The stack](docs/step-0.2.md)
- [x] [0.3 Terminal calculator](docs/step-0.3.md)
- [ ] 0.4 GTK 4 window and display
- [ ] 0.5 Keyboard, SHIFT, USER and ALPHA
- [ ] 0.6 Registers, flags and display formats
- [ ] 0.7 Programs
- [ ] 0.8 Saved state and AppImage

<sub>v0.3.0 · made by Claude AI</sub>
