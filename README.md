# hp41c-scheme

An HP-41C style calculator in CHICKEN Scheme 5.4 and GTK 4, built one small step at a time.
The calculator is written in R7RS Scheme.
It imitates the calculator's behavior. It does not emulate the processor or use HP's ROMs.

**Version 0.1.1:** the number type, as an R7RS library.

## Use it

```sh
chicken-install r7rs test   # once, if you don't have the eggs (may need root)
make test                   # build and run the tests
make repl                   # try it interactively
```

## Steps

- [x] [0.1 Numbers](docs/step-0.1.md)
- [ ] 0.2 The stack
- [ ] 0.3 Terminal calculator
- [ ] 0.4 GTK 4 window and display
- [ ] 0.5 Keyboard, SHIFT, USER and ALPHA
- [ ] 0.6 Registers, flags and display formats
- [ ] 0.7 Programs
- [ ] 0.8 Saved state and AppImage

<sub>v0.1.1 · made by Claude AI</sub>
