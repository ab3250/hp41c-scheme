(module zlib (zlib-compressing-output-port
              zlib-decompressing-input-port
              open-zlib-compressed-output-port
              open-zlib-compressed-input-port)
(import scheme chicken.base)
(include "zlib.scm"))
