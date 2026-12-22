;;;; to-hex.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Aug '17
;;;; Kon Lovett, Aug '10

(declare
  (bound-to-procedure ##sys#signal-hook))

#>
static void
bv_to_hex( uint8_t *out, uint8_t *in, int off, int len )
{
  static char digits[] = "0123456789abcdef";

  if (len <= 0) return;

  in += off;
  while (len--) {
    *out++ = (uint8_t) digits[ *in >> 4 ];
    *out++ = (uint8_t) digits[ *in++ & 0x0f ];
  }
}

static void
hex_to_bv( uint8_t *out, uint8_t *in, int off, int len )
{
# define hex_nibble(c)  (isdigit(c) ? ((c) - '0') : (((c) - 'a') + 10))

  if (len <= 0) return;

  in += off;
  while (0 <= (len -= 2)) {
    unsigned char in0 = tolower( (char) in[0] );
    unsigned char in1 = tolower( (char) in[1] );
    *out++ = (hex_nibble( (char) in0 ) << 4) | hex_nibble( (char) in1 );
    in += 2;
  }

# undef hex_nibble
}
<#

(module to-hex

(;export
  ;
  mem_to_hex
  s8vec_to_hex
  u8vec_to_hex
  blob_to_hex
  str_to_hex
  ;
  hex_to_str
  hex_to_blob)

(import scheme)
(import (chicken base))
(import (chicken type))
(import (chicken foreign))
(import (chicken fixnum))
(import (chicken blob))

;;

(: str_to_hex (string string fixnum fixnum -> string))
(: blob_to_hex (string blob fixnum fixnum -> string))
(: u8vec_to_hex (string u8vector fixnum fixnum -> string))
(: s8vec_to_hex (string s8vector fixnum fixnum -> string))
(: mem_to_hex (string pointer fixnum fixnum -> string))
(: hex_to_str (string string fixnum fixnum -> string))
(: hex_to_blob (blob string fixnum fixnum -> blob))

;;

(define C_str_to_hex
  (foreign-lambda void "bv_to_hex" nonnull-scheme-pointer nonnull-scheme-pointer int int))

(define C_blob_to_hex
  (foreign-lambda void "bv_to_hex" nonnull-scheme-pointer nonnull-blob int int))

(define C_u8vec_to_hex
  (foreign-lambda void "bv_to_hex" nonnull-scheme-pointer nonnull-u8vector int int))

(define C_s8vec_to_hex
  (foreign-lambda*
      void ((nonnull-scheme-pointer out) (nonnull-s8vector in) (int off) (int len))
    "bv_to_hex( out, ((uint8_t *) in), off, len );"))

(define C_mem_to_hex
  (foreign-lambda void "bv_to_hex" nonnull-scheme-pointer nonnull-c-pointer int int))

;;

(define C_hex_to_str
  (foreign-lambda void "hex_to_bv" nonnull-scheme-pointer nonnull-scheme-pointer int int))

;;

(define (check-string-buffer loc obj len)
  (unless (string? obj)
    (##sys#signal-hook #:type-error loc "bad argument type - not a string" obj) )
  (unless (<= len (string-length obj))
    (##sys#signal-hook #:bounds-error loc "insufficient string length for buffer" obj len) )
  obj )

(define (check-blob-buffer loc obj len)
  (unless (blob? obj)
    (##sys#signal-hook #:type-error loc "bad argument type - not a blob" obj) )
  (unless (<= len (blob-size obj))
    (##sys#signal-hook #:bounds-error loc "insufficient blob size for buffer" obj len) )
  obj )

;;

(define (str_to_hex out in off len)
  (C_str_to_hex (check-string-buffer 'str_to_hex out (fx* len 2)) in off len)
  out )

(define (blob_to_hex out in off len)
  (C_blob_to_hex (check-string-buffer 'blob_to_hex out (fx* len 2)) in off len)
  out )

(define (u8vec_to_hex out in off len)
  (C_u8vec_to_hex (check-string-buffer 'u8vec_to_hex out (fx* len 2)) in off len)
  out )

(define (s8vec_to_hex out in off len)
  (C_s8vec_to_hex (check-string-buffer 's8vec_to_hex out (fx* len 2)) in off len)
  out )

(define (mem_to_hex out in off len)
  (C_mem_to_hex (check-string-buffer 'mem_to_hex out (fx* len 2)) in off len)
  out )

;;

(define (hex_to_str out in off len)
  (C_hex_to_str (check-string-buffer 'hex_to_str out (fx/ len 2)) in off len)
  out )

(define (hex_to_blob out in off len)
  (C_hex_to_str (check-blob-buffer 'hex_to_blob out (fx/ len 2)) in off len)
  out )

) ;module to-hex
