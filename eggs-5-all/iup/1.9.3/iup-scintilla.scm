;; {{{ Data types

(foreign-declare
	"#include <iup.h>\n"
	"#include <iup_scintilla.h>\n")
	
(include "iup-types.scm")

;; }}}

;; {{{ Scintilla text editor control

(define scintilla
  (make-constructor-procedure
  	(foreign-lambda nonnull-ihandle "IupScintilla")))

;; }}}

;; {{{ Library setup

(foreign-code "IupScintillaOpen();")

;; }}}

;; vim: set ai et ts=2 sts=2 sw=2: ;;
