.POSIX:

all:
	chicken-install -n

test: all
	csi -s tests/run.scm

clean:
	rm -f *.{import.scm,build.sh,install.sh,link,o,so,types}
