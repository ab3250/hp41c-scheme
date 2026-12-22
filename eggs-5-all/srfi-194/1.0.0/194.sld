; SPDX-FileCopyrightText: 2020 Arvydas Silanskas
; SPDX-License-Identifier: MIT

(define-library (srfi 194)
  (import (scheme base)
          (scheme case-lambda)
          (scheme inexact)
          (scheme complex)
          (scheme write)
          (srfi 27)
          (srfi 27 distributions)
          (srfi 27 uniform-random)
          (srfi 133)
          (srfi 158)
          (except (chicken base) vector-copy!)
          (chicken platform)
          (chicken type))
  (export
   clamp-real-number
   current-random-source
   with-random-source
   make-random-integer-generator
   make-random-u1-generator
   make-random-u8-generator make-random-s8-generator
   make-random-u16-generator make-random-s16-generator
   make-random-u32-generator make-random-s32-generator
   make-random-u64-generator make-random-s64-generator
   make-random-boolean-generator
   make-random-char-generator
   make-random-string-generator
   make-random-real-generator
   make-random-rectangular-generator
   make-random-polar-generator
   make-bernoulli-generator
   make-binomial-generator
   make-categorical-generator
   make-normal-generator
   make-exponential-generator
   make-geometric-generator
   make-poisson-generator
   make-zipf-generator
   make-sphere-generator
   make-ellipsoid-generator
   make-ball-generator
   make-random-source-generator
   gsampling)
  (begin (register-feature! 'srfi-194))
  (include "194-impl.scm")
  (include "zipf-zri.scm")
  (include "sphere.scm"))
