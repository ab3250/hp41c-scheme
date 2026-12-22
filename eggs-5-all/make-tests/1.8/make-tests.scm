(import
  (chicken file posix)
  srfi-1
  (chicken port)
  (chicken pretty-print)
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
  brev-separate
  (chicken process-context)
  (chicken file)
  (chicken io))

(include "make-tests.brev")
