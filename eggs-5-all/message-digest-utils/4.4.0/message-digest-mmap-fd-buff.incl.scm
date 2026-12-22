
(import (only memory-mapped-files map-file-to-memory
                                  unmap-file-from-memory
                                  memory-mapped-file-pointer
                                  map/file map/shared prot/read))

(define MMAP-FLAGS (+ map/file map/shared))

;@siz will NOT be false
(define (memory-mapped-buffer loc fd siz chk)
  ;`amt' used as sizeof current/previous mapped region
  (let ((amt (buffer-byte-size siz chk))
        (chunk (make-message-digest-raw-chunk #f 0 0))
        (rem siz)
        (mmap (the (or false (struct mmap)) #f)) )
    ;drop current/previous mapped region
    (define (finalize) (unmap-file-from-memory mmap amt)) ;unnecessary when "all"
    ;add current/next mapped region
    (define (next-region off)
      (set! mmap (map-file-to-memory #f amt prot/read MMAP-FLAGS fd off))
      (message-digest-raw-chunk-object-set! chunk (memory-mapped-file-pointer mmap))
      (message-digest-raw-chunk-size-set! chunk amt) )
    ;all or parts?
    (if (= amt siz)
        ;then map whole file
        (begin
          (next-region 0)
          (values chunk #f finalize) )
        ;else chunking mapping & unmapping unpdater
        (let ((off 0))
          ;FIXME pass fd in message-digest-raw-chunk?
          (define (updater)
            (define (reader len)
              ;drop current/previous mapped region
              (when mmap (finalize))
              ;next sizeof mapped region
              (set! amt len)
              (next-region off)
              ;next state
              (set! rem (- rem len))
              (set! off (+ off len))
              ;maybe more
              chunk )
            ;`finalize' invoked by caller when done (#f result)
            (and (not (zero? rem))
                 (reader (min rem (message-digest-raw-chunk-size chunk)))) )
          ;now know `amt' is chunk-size (fixnum)
          (message-digest-raw-chunk-size-set! chunk amt)
          (values chunk updater finalize)) ) ) )

#|
;(assert (and (not (negative? siz)) (or (infinity? siz) (integer? siz))) 'XXX "invalid size" siz)
;-> read-until or (integer?/check siz) ->

;map-file-to-memory 1st arg ptr to alloc'ed buff of chunk-size, not #f
;(null-ptr) - so mapping chunk-size or remainder each on each update call

; (siz = true | buf < siz) ? read-until(fd-mmap) : read-all(fd-mmap)
(define (mapped-fileno-buffer loc fd siz buf)
  ;read fd until EOF using amt sized chunk
  ;EOF does not only mean read amount = 0 but also errno = 0
  ;what about interrupted reads
  (read-until loc fd (if (true? siz) buf (min siz buf))) )
|#
