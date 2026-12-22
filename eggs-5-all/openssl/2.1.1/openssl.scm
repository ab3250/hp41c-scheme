(module openssl ()
  (import scheme)
  (import (chicken module))
  (import (openssl socket))
  (reexport (openssl socket))

)
