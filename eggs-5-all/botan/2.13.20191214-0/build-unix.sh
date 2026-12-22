#!/bin/sh
exec "$CHICKEN_CSC" \
	$(pkg-config --cflags botan-2 | xargs -n1 echo -C) \
	$(pkg-config --libs botan-2 | xargs -n1 echo -L) \
	"$@"

