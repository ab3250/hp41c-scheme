#!/bin/sh

set -e
cd '/home/felix/chicken/5/operations/trunk'

mkdir -p ${DESTDIR}'/home/felix/.local/lib/chicken/11'
install -m 644 '/home/felix/chicken/5/operations/trunk/operations.static.o' ${DESTDIR}'/home/felix/.local/lib/chicken/11/operations.o'
install -m 644 '/home/felix/chicken/5/operations/trunk/operations.link' ${DESTDIR}'/home/felix/.local/lib/chicken/11/operations.link'

mkdir -p ${DESTDIR}'/home/felix/.local/lib/chicken/11'
rm -f ${DESTDIR}'/home/felix/.local/lib/chicken/11/operations.so'
install -m 755 '/home/felix/chicken/5/operations/trunk/operations.so' ${DESTDIR}'/home/felix/.local/lib/chicken/11/operations.so'

mkdir -p ${DESTDIR}'/home/felix/.local/lib/chicken/11'
rm -f ${DESTDIR}'/home/felix/.local/lib/chicken/11/operations.import.so'
install -m 755 '/home/felix/chicken/5/operations/trunk/operations.import.so' ${DESTDIR}'/home/felix/.local/lib/chicken/11/operations.import.so'

mkdir -p ${DESTDIR}'/home/felix/.local/lib/chicken/11'
rm -f ${DESTDIR}'/home/felix/.local/lib/chicken/11/operations.egg-info'
cat >${DESTDIR}'/home/felix/.local/lib/chicken/11/operations.egg-info' <<ENDINFO
((installed-files
   "/home/felix/.local/lib/chicken/11/operations.o"
   "/home/felix/.local/lib/chicken/11/operations.link"
   "/home/felix/.local/lib/chicken/11/operations.so"
   "/home/felix/.local/lib/chicken/11/operations.import.so")
 (synopsis "The T object system")
 (category oop)
 (license "BSD")
 (author "Felix Winkelmann")
 (dependencies srfi-1)
 (test-dependencies test)
 (components (extension operations)))
ENDINFO
