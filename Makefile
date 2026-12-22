# hp41c-scheme v0.1.0 -- made by Claude AI
CSC  = csc
CSI  = csi

.PHONY: all test repl clean

all: hp-number.so

# -s builds a loadable library, -J writes hp-number.import.scm
hp-number.so: hp-number.scm
	$(CSC) -s -J -O2 $<

test: hp-number.so
	$(CSI) -s tests/run.scm

repl: hp-number.so
	$(CSI) -R hp-number

clean:
	rm -f *.so *.import.scm *.o
