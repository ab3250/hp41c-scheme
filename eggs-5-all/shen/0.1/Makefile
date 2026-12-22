default: klambda egg shen

klambda:
	csi -s "build-chicken-shen.scm"
shen:
	csc chicken-shen.scm
egg:
	chicken-install -n

install:
	chicken-install

clean:
	rm -f  *.import.scm *.log *.types *.c\
        *.o *.so *.link *install.sh *build.sh\
        *.core chicken-shen 
