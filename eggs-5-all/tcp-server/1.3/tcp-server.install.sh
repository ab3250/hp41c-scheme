#!/bin/sh

set -e
cd '/home/felix/chicken/5/tcp-server/trunk'

mkdir -p ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11'
install -m 644 '/home/felix/chicken/5/tcp-server/trunk/tcp-server.static.o' ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.o'
install -m 644 '/home/felix/chicken/5/tcp-server/trunk/tcp-server.link' ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.link'

mkdir -p ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11'
rm -f ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.so'
install -m 755 '/home/felix/chicken/5/tcp-server/trunk/tcp-server.so' ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.so'

mkdir -p ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11'
rm -f ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.import.so'
install -m 755 '/home/felix/chicken/5/tcp-server/trunk/tcp-server.import.so' ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.import.so'

mkdir -p ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11'
rm -f ${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.egg-info'
cat >${DESTDIR}'/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.egg-info' <<ENDINFO
((installed-files
   "/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.o"
   "/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.link"
   "/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.so"
   "/home/felix/chicken/chicken-core/lib/chicken/11/tcp-server.import.so")
 (synopsis "A simple generic multithreaded tcp-server")
 (category net)
 (license "BSD")
 (author "felix")
 (dependencies srfi-18)
 (components (extension tcp-server)))
ENDINFO
