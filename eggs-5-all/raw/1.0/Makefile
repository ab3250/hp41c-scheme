.POSIX:

INSTALL_DIR = $(PWD)/installation

all: install-local

test: install-local
	CHICKEN_INCLUDE_PATH=$(PWD) chicken-csi tests/run.scm

interactive: install-local
	CHICKEN_INCLUDE_PATH=$(PWD) chicken-csi -R raw

install-local:
	mkdir -p $(INSTALL_DIR)
	CHICKEN_INSTALL_REPOSITORY=$(INSTALL_DIR) chicken-install

clean:
	rm -rf $(INSTALL_DIR)
	rm -f *.{import.scm,build.sh,install.sh,link,o,so}
