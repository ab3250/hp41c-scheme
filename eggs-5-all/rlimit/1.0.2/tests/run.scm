;;;; rlimit-test.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '23

(import test)

(test-begin "Rlimit")

;;;

(import rlimit)

(define KNOWN-RLMITS `(
  (rlimit/as . ,rlimit/as)
  (rlimit/core . ,rlimit/core)
  (rlimit/cpu . ,rlimit/cpu)
  (rlimit/data . ,rlimit/data)
  (rlimit/fsize . ,rlimit/fsize)
  (rlimit/locks . ,rlimit/locks)
  (rlimit/memlock . ,rlimit/memlock)
  (rlimit/msgqueue . ,rlimit/msgqueue)
  (rlimit/nice . ,rlimit/nice)
  (rlimit/nofile . ,rlimit/nofile)
  (rlimit/nproc . ,rlimit/nproc)
  (rlimit/ofile . ,rlimit/ofile)
  (rlimit/rss . ,rlimit/rss)
  (rlimit/rtprio . ,rlimit/rtprio)
  (rlimit/rttime . ,rlimit/rttime)
  (rlimit/sigpending . ,rlimit/sigpending)
  (rlimit/stack . ,rlimit/stack)
  (rlimit/vmem . ,rlimit/vmem)))

(print)
(print "Known Limits")
(print "------------")
(for-each print KNOWN-RLMITS)

(cond-expand
  ;FIXME check BSD for RLMITs
  ((or macosx netbsd freebsd openbsd)
    (test-error "has no rlimit/locks" (rlimit rlimit/locks)) )
  (else
    (print "rlimit/locks = " (rlimit rlimit/locks))
    (test-assert (number? (rlimit rlimit/locks))) ) )
(print "rlimit/core = " (rlimit rlimit/core))
(test-assert (number? (rlimit rlimit/core)))

;;;

(test-end "Rlimit")

(test-exit)
