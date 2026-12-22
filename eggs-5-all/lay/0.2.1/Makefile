all: doc test

doc: docs/lay.html

test: lay tests/*.scm
	chicken-install -test

lay: *.scm
	chicken-install -n

docs/lay.html: docs/lay.wiki lay
	./lay svnwiki2html
	svnwiki2html --title lay --css ./css.css docs/lay.wiki > docs/lay.html
	sed -i '' "1s|^|<div class='fossil-doc' data-title='Home'>\n|" docs/lay.html

clean:
	fossil clean
