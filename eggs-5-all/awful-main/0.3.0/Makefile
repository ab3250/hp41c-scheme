all: README.wiki build

build:
	chicken-install
	make -C example clean all

run:
	./example/main --port=9092 --web-root=./static --args name Joe

README.wiki: README.md
	markdown-svnwiki -e wiki README.md
