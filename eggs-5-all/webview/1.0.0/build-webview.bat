@echo off
%CHICKEN_CSC% -O2 -d1 -C %CFLAGS% -C -DWEBVIEW_WINAPI -L -ladvapi32 -L %LDFLAGS% -L -luser32 -L -lgdi32 -L -lole32 -L -loleaut32 -L -luuid webview.impl.c %*
