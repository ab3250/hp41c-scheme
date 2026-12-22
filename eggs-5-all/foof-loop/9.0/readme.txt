This egg includes a CHICKEN port of foof-loop.

The egg has been carefully set up such that all the upstream files
(foof-loop.scm, foof-loop.txt, syn-param.scm, and test-foof-loop.scm)
can be drop-in replaced when a new version is released.

This means the egg is compiled using the case insensitive reader
option, the test suite is shimmed by some code that uses the test egg
under the hood.

If you make any changes, please only change the CHICKEN-specific
files, so foof-loop-module.scm, foof-loop.egg, tests/run.scm and
tests/test-shim.scm.

The canonical location for this code is https://mumble.net/~campbell/scheme/
but at the time of writing, a slightly newer version was available at
https://mumble.net/~campbell/darcs/foof-loop/.
