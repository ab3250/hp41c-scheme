(import
 brev-separate
 (chicken file posix)
 (chicken process-context)
 (chicken file)
 (chicken port)
 srfi-1
 (rename
  uri-common
  (uri-reference reference)
  (absolute-uri absolute)
  (uri-path path)
  (uri-query query)
  (uri-fragment fragment)
  (uri-host host)
  (uri-reference? reference?)
  (absolute-uri? absolute?)
  (uri-path-absolute? path-absolute?)
  (uri-path-relative? path-relative?)
  (uri-relative-to relative-to)
  (uri-relative-from relative-from))
 (chicken io))

(include "make-tests.brev")
