@echo off
%CHICKEN_CSC% -O2 -d0 -C %CFLAGS% -L -lssl -L -lcrypto -L -lgdi32 -L %LDFLAGS% %*
