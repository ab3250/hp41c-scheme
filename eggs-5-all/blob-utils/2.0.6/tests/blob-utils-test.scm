;;;; blob-utils-test.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18

(import test)

(test-begin "Blob Utils")

;;;;

(import scheme)
(import (chicken base))
(import (chicken blob))
(import (srfi 4))

;;

(import blob-set-int)

(test-group "Low-Level Set UInt"
  (let ((blb (make-blob 10)))
    (blob-set-u16-le! blb #x0606)
    (let ((str (blob->string blb)))
      (test "low byte set" (integer->char #x06) (string-ref str 0)) ) )
)

(import blob-hexadecimal)

(test-group "-> Hex"
	(test "414243444546" (blob->hex (string->blob "ABCDEF")))
	(test "4243444546" (blob->hex (string->blob "ABCDEF") 1))
	(test "4243" (blob->hex (string->blob "ABCDEF") 1 3))
)

(import pack-integer)

(test-group "Pack Integer"
  (let ((res (pack-u8 #x2d)))
    (test-assert "pack-u8" (string? res))
    (test "pack-u8 byte set" (integer->char #x2d) (string-ref res 0)) )

  (let ((res (pack-integer #x2d #:kind 'string)))
    (test-assert "pack-integer u8" (string? res))
    (test "pack-integer u8 byte set" (integer->char #x2d) (string-ref res 0)) )

  (let ((res (pack-integer #x0706 #:kind 'blob #:order 'little-endian)))
    (test-assert "pack-integer u16" (blob? res))
    (let ((str (blob->string res)))
      (test "pack-integer u16 low byte set" (integer->char #x06) (string-ref str 0))
      (test "pack-integer u16 high byte set" (integer->char #x07) (string-ref str 1)) ) )
)

(test-group "Pack Integer (u8vector source)"

  (let* ((u8v (make-u8vector 10))
         (res (pack-u8 #x2d #:kind u8v)) )
    (test-assert "pack-u8" (u8vector? res))
    (test-assert "pack-u8" (eq? u8v res))
    (test "pack-u8 byte set" #x2d (u8vector-ref res 0)) )

    (let* ((u8v (make-u8vector 10))
           (res (pack-integer #x2d #:kind u8v)) )
      (test-assert "pack-integer u8" (u8vector? res))
      (test-assert "pack-integer u8" (eq? u8v res))
      (test "pack-integer u8 byte set" #x2d (u8vector-ref res 0)) )

    (let* ((u8v (make-u8vector 10))
           (res (pack-integer #x0706 #:kind u8v #:order 'little-endian)) )
      (test-assert "pack-integer u16" (u8vector? res))
      (test-assert "pack-integer u16" (eq? u8v res))
      (test "pack-integer u16 low byte set" #x06 (u8vector-ref res 0))
      (test "pack-integer u16 high byte set" #x07 (u8vector-ref res 1)) )
)

(import blob-utils)

(test-group "Set Int"
  (let ((blb (make-blob 10)))
    (bytes-set-s16! blb 0 #x0606)
    (let ((str (blob->string blb)))
      (test "low byte set" (integer->char #x06) (string-ref str 0)) ) )
)

(test-group "-> Hex"
	(test "414243444546" (bytes->hexstring "ABCDEF"))
	(test "4243444546" (bytes->hexstring "ABCDEF" 1))
	(test "4243" (bytes->hexstring "ABCDEF" 1 3))
)

;;;

(test-end "Blob Utils")

(test-exit)
