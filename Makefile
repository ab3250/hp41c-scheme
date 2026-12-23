# hp41c-scheme v1.1.0 -- made by Claude AI
# -R r7rs loads the r7rs egg, so files can use define-library.
CSC  = csc -X r7rs -R r7rs
CSI  = csi -R r7rs

NAMES = number math stack display machine functions entry words program calc user loader state store terminal keymap
LIBS  = $(NAMES:%=hp41.%.so)

# Function files for `make run` and `make window` to load, for example:
#   make run FILES="examples/functions.txt examples/functions.scm"
FILES =

# Keep everything in another folder than ~/.config/hp41c-scheme:
#   make window DIR=/some/folder
DIR =
OPTIONS = $(if $(DIR),--dir "$(DIR)")

.PHONY: all run window executable test repl clean

all: $(LIBS)

# CHICKEN looks for the library (hp41 number) in a file named hp41.number.so.
# -s builds a loadable library, -J writes hp41.number.import.scm
hp41.%.so: hp41/%.scm
	$(CSC) -s -J -O2 $< -o $@

# A library must be built after the ones it imports.
hp41.stack.so:      hp41.number.so
hp41.math.so:       hp41.number.so
hp41.display.so:    hp41.number.so
hp41.words.so:      hp41.number.so hp41.display.so
hp41.machine.so:    hp41.stack.so hp41.display.so
hp41.functions.so:  hp41.machine.so hp41.math.so
hp41.entry.so:      hp41.number.so
hp41.program.so:    hp41.functions.so hp41.words.so
hp41.calc.so:       hp41.program.so hp41.entry.so
hp41.user.so:       hp41.machine.so hp41.math.so hp41.words.so
hp41.loader.so:     hp41.calc.so hp41.user.so
hp41.state.so:      hp41.calc.so
hp41.store.so:      hp41.state.so hp41.loader.so
hp41.terminal.so:   hp41.store.so

run: $(LIBS)
	@$(CSI) -s calculator.scm $(OPTIONS) $(FILES)

# The window is separate, because only it needs GTK and the gtk4 egg.
hp41.window.so: hp41.store.so hp41.keymap.so | gtk4-egg-1.3

# Stop with some advice if the egg is missing or too old.
.PHONY: gtk4-egg-1.3
gtk4-egg-1.3:
	@chicken-status gtk4 2>/dev/null | grep -qE 'version: (1\.([3-9]|[1-9][0-9])|[2-9])' || \
	  { echo "The window needs the gtk4 egg, version 1.3 or later:"; \
	    echo "    cd gtk4-egg/gtk4-egg && chicken-install -s"; exit 1; }

window: $(LIBS) hp41.window.so
	@$(CSI) -s window.scm $(OPTIONS) $(FILES)

# One file that runs without CHICKEN or GTK installed: an AppImage.
# The first time, this downloads the tools that pack it.
executable: $(LIBS) hp41.window.so
	packaging/make-appimage.sh

test: $(LIBS)
	$(CSI) -s tests/run.scm
	$(CSI) -s tests/stack.scm
	$(CSI) -s tests/math.scm
	$(CSI) -s tests/calc.scm
	$(CSI) -s tests/memory.scm
	$(CSI) -s tests/user.scm
	$(CSI) -s tests/program.scm
	$(CSI) -s tests/loader.scm
	$(CSI) -s tests/state.scm
	$(CSI) -s tests/keymap.scm

# No -R r7rs here: it would replace 25 standard names in the REPL and
# print a note about each one.  The compiled libraries don't need it.
repl: $(LIBS)
	@csi -q -R "(hp41 number)" -R "(hp41 stack)" -R "(hp41 display)" -R "(hp41 calc)"

clean:
	rm -f *.so *.import.scm *.o *.AppImage
	rm -rf packaging/AppDir packaging/hp41c packaging/build.log
