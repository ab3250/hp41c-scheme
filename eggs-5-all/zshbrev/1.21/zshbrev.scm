(import
  (chicken port)
  (chicken file)
  srfi-1
  srfi-69
  (chicken process-context)
  (chicken string)
  (chicken pathname)
  (chicken pretty-print)
  (rename match-generics (define-dx define))
  define-options
  (chicken file posix)
  (chicken io)
  brev-separate
  scsh-process
  strse
	anaphora
  (chicken process-context posix))

(include "zshbrev.brev")
