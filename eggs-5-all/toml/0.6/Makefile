##
# Toml
#
# @file
# @version 0.1

.PHONY: salmonella
salmonella:
	rm -rf report
	rm -f toml*.so
	salmonella --keep-repo --repo-dir=./petri-dish; \
	salmonella-html-report ./salmonella.log report

# end
