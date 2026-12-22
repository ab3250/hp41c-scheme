#!/bin/sh

set -e
PATH='/home/felix/chicken/chicken-core/bin':$PATH
export CHICKEN_CC='/home/felix/chicken/ccache/gcc'
export CHICKEN_CXX='g++'
export CHICKEN_CSC='/home/felix/chicken/chicken-core/bin/csc'
export CHICKEN_CSI='/home/felix/chicken/chicken-core/bin/csi'
cd '/home/felix/chicken/5/tcp-server/trunk'

'/home/felix/chicken/chicken-core/bin/chicken-do' '/home/felix/chicken/5/tcp-server/trunk/tcp-server.so' '/home/felix/chicken/5/tcp-server/trunk/tcp-server.import.scm' : 'tcp-server.scm' '/home/felix/chicken/5/tcp-server/trunk/tcp-server.egg'    : '/home/felix/chicken/chicken-core/bin/csc' -host -D compiling-extension -J -s -setup-mode -I /home/felix/chicken/5/tcp-server/trunk -C -I/home/felix/chicken/5/tcp-server/trunk '-O2' '-d1' 'tcp-server.scm'  -o '/home/felix/chicken/5/tcp-server/trunk/tcp-server.so'

'/home/felix/chicken/chicken-core/bin/chicken-do' '/home/felix/chicken/5/tcp-server/trunk/tcp-server.static.o' '/home/felix/chicken/5/tcp-server/trunk/tcp-server.link' : 'tcp-server.scm' '/home/felix/chicken/5/tcp-server/trunk/tcp-server.egg'   : '/home/felix/chicken/chicken-core/bin/csc' -setup-mode -static -I /home/felix/chicken/5/tcp-server/trunk -emit-link-file '/home/felix/chicken/5/tcp-server/trunk/tcp-server.link' -host -D compiling-extension -c -unit tcp-server -D compiling-static-extension -C -I/home/felix/chicken/5/tcp-server/trunk '-O2' '-d1' 'tcp-server.scm' -o '/home/felix/chicken/5/tcp-server/trunk/tcp-server.static.o'

'/home/felix/chicken/chicken-core/bin/chicken-do' '/home/felix/chicken/5/tcp-server/trunk/tcp-server.import.so' : 'tcp-server.import.scm' : '/home/felix/chicken/chicken-core/bin/csc' -setup-mode -s -host -I /home/felix/chicken/5/tcp-server/trunk -C -I/home/felix/chicken/5/tcp-server/trunk '-O2' '-d0' 'tcp-server.import.scm' -o '/home/felix/chicken/5/tcp-server/trunk/tcp-server.import.so'
