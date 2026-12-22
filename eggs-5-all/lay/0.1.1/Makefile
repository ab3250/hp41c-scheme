all: test docs/lay.html

test: lay
	chicken-install -test

lay: *.scm
	chicken-install

docs/lay.html: docs/lay.wiki
	svnwiki2html --title lay --css ./css.css docs/lay.wiki > docs/lay.html
	sed -i '' "1s|^|<div class='fossil-doc' data-title='Home'>\n|" docs/lay.html

clean:
	fossil clean
