#!/bin/sh

set -e
PATH='/home/felix/.local/bin':$PATH
export CHICKEN_CC='cc'
export CHICKEN_CXX='c++'
export CHICKEN_CSC='/home/felix/.local/bin/csc'
export CHICKEN_CSI='/home/felix/.local/bin/csi'
cd '/home/felix/chicken/5/operations/trunk'

'/home/felix/.local/bin/chicken-do' '/home/felix/chicken/5/operations/trunk/operations.so' '/home/felix/chicken/5/operations/trunk/operations.import.scm' : 'operations.scm' '/home/felix/chicken/5/operations/trunk/operations.egg'    : '/home/felix/.local/bin/csc' -host -D compiling-extension -J -s -regenerate-import-libraries -setup-mode -I /home/felix/chicken/5/operations/trunk -C -I/home/felix/chicken/5/operations/trunk '-O2' '-d1' 'operations.scm'  -o '/home/felix/chicken/5/operations/trunk/operations.so'

'/home/felix/.local/bin/chicken-do' '/home/felix/chicken/5/operations/trunk/operations.static.o' '/home/felix/chicken/5/operations/trunk/operations.link' : 'operations.scm' '/home/felix/chicken/5/operations/trunk/operations.egg'   : '/home/felix/.local/bin/csc' -regenerate-import-libraries -M -setup-mode -static -I /home/felix/chicken/5/operations/trunk -emit-link-file '/home/felix/chicken/5/operations/trunk/operations.link' -host -D compiling-extension -c -unit operations -D compiling-static-extension -C -I/home/felix/chicken/5/operations/trunk '-O2' '-d1' 'operations.scm' -o '/home/felix/chicken/5/operations/trunk/operations.static.o'

'/home/felix/.local/bin/chicken-do' '/home/felix/chicken/5/operations/trunk/operations.import.so' : 'operations.import.scm' : '/home/felix/.local/bin/csc' -setup-mode -s -host -I /home/felix/chicken/5/operations/trunk -C -I/home/felix/chicken/5/operations/trunk '-O2' '-d0' 'operations.import.scm' -o '/home/felix/chicken/5/operations/trunk/operations.import.so'
