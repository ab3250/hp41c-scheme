(import scheme)
(import (chicken base))
(import (chicken blob))
(import (chicken file))
(import (chicken format))
(import (chicken io))
(import (chicken irregex))
(import (chicken port))
(import (chicken process))
(import (chicken process-context))
(import (chicken string))
(import (chicken tcp))

(import http-client)
(import (openssl cipher))
(import (openssl digest))
(import (openssl random))
(import (openssl socket))
(import (openssl version))
(import server-test)
(import spiffy)
(import test)
(import uri-common)

(test-group "(openssl cipher)"
  (include "cipher-test.scm"))
(test-group "(openssl digest)"
  (include "digest-test.scm"))
(test-group "(openssl random)"
  (include "random-test.scm"))
(test-group "(openssl socket)"
  (include "socket-test.scm"))
(test-group "(openssl version)"
  (include "version-test.scm"))

(test-exit)
