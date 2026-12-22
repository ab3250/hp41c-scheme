#!/bin/sh

set -e
cd '/home/ckellermann/src/tools/chicken-eggs/4/exif/trunk'

mkdir -p ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9'
install -m 644 '/home/ckellermann/src/tools/chicken-eggs/4/exif/trunk/exif.static.o' ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.o'
install -m 644 '/home/ckellermann/src/tools/chicken-eggs/4/exif/trunk/exif.link' ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.link'

mkdir -p ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9'
rm -f ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.so'
install -m 755 '/home/ckellermann/src/tools/chicken-eggs/4/exif/trunk/exif.so' ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.so'

mkdir -p ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9'
rm -f ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.import.so'
install -m 755 '/home/ckellermann/src/tools/chicken-eggs/4/exif/trunk/exif.import.so' ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.import.so'

mkdir -p ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9'
rm -f ${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.egg-info'
cat >${DESTDIR}'/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.egg-info' <<ENDINFO
((installed-files
   "/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.o"
   "/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.link"
   "/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.so"
   "/home/ckellermann/chickens/C5.0.0/lib/chicken/9/exif.import.so")
 (synopsis
   "Binding to libexif, reading EXIF meta data from digital camera images.")
 (author "Christian Kellermann")
 (maintainer "Christian Kellermann")
 (category graphics)
 (license "BSD")
 (dependencies foreigners srfi-13)
 (components (extension exif (csc-options -L -lexif))))
ENDINFO
