(load "test1.scm")

#+(and (not macosx) (not mingw32))
(load "test2.scm")
