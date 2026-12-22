# hp41c-scheme v0.1.1 -- made by Claude AI
# -R r7rs loads the r7rs egg, so files can use define-library.
CSC  = csc -X r7rs -R r7rs
CSI  = csi -R r7rs

.PHONY: all test repl clean

all: hp41.number.so

# CHICKEN looks for the library (hp41 number) in a file named hp41.number.so.
# -s builds a loadable library, -J writes hp41.number.import.scm
hp41.number.so: hp41/number.scm
	$(CSC) -s -J -O2 $< -o $@

test: hp41.number.so
	$(CSI) -s tests/run.scm

repl: hp41.number.so
	@$(CSI) -q -R "(hp41 number)"

clean:
	rm -f *.so *.import.scm *.o
