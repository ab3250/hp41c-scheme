(module coin-change
  (coin-change coin-change/unlimited)
  (import scheme)
  (import (only (chicken base) include))
  (include "coin-change-impl.scm"))
