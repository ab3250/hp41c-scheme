#!/bin/sh
#|
exec "$CHICKEN_CSI" -s "$0" "$@"
|#

(include "custom-build.scm")

(compile ,@(command-line-arguments) -D ,libgit2-X.X -D ,libgit2-X.X.X)
