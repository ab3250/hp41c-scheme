@ECHO OFF
%CHICKEN_CSC% -O2 -d1 -C %CFLAGS% -L %LDFLAGS% mdb.impl.c midl.impl.c %*
