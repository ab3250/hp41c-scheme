@echo off
%CHICKEN_CSC% -O2 -d1 -C %CFLAGS% -L -ladvapi32 -L %LDFLAGS% tweetnacl.impl.c %*
