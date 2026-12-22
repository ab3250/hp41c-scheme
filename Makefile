# hp41c-scheme v0.2.0 -- made by Claude AI
# -R r7rs loads the r7rs egg, so files can use define-library.
CSC  = csc -X r7rs -R r7rs
CSI  = csi -R r7rs

LIBS = hp41.number.so hp41.stack.so

.PHONY: all test repl clean

all: $(LIBS)

# CHICKEN looks for the library (hp41 number) in a file named hp41.number.so.
# -s builds a loadable library, -J writes hp41.number.import.scm
hp41.%.so: hp41/%.scm
	$(CSC) -s -J -O2 $< -o $@

# The stack imports the number library, so that one must be built first.
hp41.stack.so: hp41.number.so

test: $(LIBS)
	$(CSI) -s tests/run.scm
	$(CSI) -s tests/stack.scm

repl: $(LIBS)
	@$(CSI) -q -R "(hp41 number)" -R "(hp41 stack)"

clean:
	rm -f *.so *.import.scm *.o
