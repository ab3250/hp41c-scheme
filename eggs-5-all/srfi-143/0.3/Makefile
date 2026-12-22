CHICKEN_CLEAN		:= chicken-clean
CHICKEN_INSTALL		:= chicken-install
SALMONELLA		:= salmonella
SALMONELLA_LOG		:= salmonella.log
SALMONELLA_LOG_VIEWER	:= salmonella-log-viewer
SRFI   			:= srfi-143.scm
TEST_NEW_EGG		:= test-new-egg

all: test

clean:
	$(CHICKEN_CLEAN)
	rm -f $(SALMONELLA_LOG)

compile:
	$(CHICKEN-INSTALL) -n

salmonella:
	$(SALMONELLA)

test:
	$(CHICKEN_INSTALL) -n -test

view:
	$(SALMONELLA_LOG_VIEWER) $(SALMONELLA_LOG)
