.POSIX:

INSTALL_DIR = $(PWD)/installation

all: local-install

test: local-install
	CHICKEN_INCLUDE_PATH=$(PWD) chicken-csi tests/run.scm

interact: local-install
	CHICKEN_INCLUDE_PATH=$(PWD) chicken-csi -R matchertext

local-install:
	mkdir -p $(INSTALL_DIR)
	CHICKEN_INSTALL_REPOSITORY=$(INSTALL_DIR) chicken-install

clean:
	rm -rf $(INSTALL_DIR)
	rm -f *.{import.scm,build.sh,install.sh,link,o,so}
