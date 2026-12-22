@echo off
"%CHICKEN_CSC%" -O2 -d0 -C "%CFLAGS%" -L "-lssl -lcrypto -lgdi32" -L "%LDFLAGS%" %*
