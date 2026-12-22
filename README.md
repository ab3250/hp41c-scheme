# hp41c-scheme

An HP-41C style calculator in CHICKEN Scheme 5.4 and GTK 4, built one small step at a time.
The calculator is written in R7RS Scheme.
It imitates the calculator's behavior. It does not emulate the processor or use HP's ROMs.

**Version 0.5.0:** a GTK 4 window, and a terminal version, both able to load your own functions.

![The calculator window](docs/window-0.5.png)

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
- [ ] 0.6 Keyboard, SHIFT, USER and ALPHA
- [ ] 0.7 Registers, flags and display formats
- [ ] 0.8 Programs with tests, jumps and loops
- [ ] 0.9 Saved state and AppImage

<sub>v0.5.0 · made by Claude AI</sub>
