
(define-record-type char-seq-cursor-type
  (make-char-seq-cursor buffer pos next)
  char-seq-cursor?
  (buffer csc-buffer)
  (pos csc-pos)
  (next csc-next))

(define end-of-char-seq-cursor
  (delay (make-char-seq-cursor #f 0 #f)))

(define (read-chunk in max-chunk-size)
  (let loop ((chars '())
             (max-chunk-size max-chunk-size))
    (or (and-let* (((positive? max-chunk-size))
                   ((or (char-ready? in) (null? chars)))
                   (char (read-char in))
                   ((not (eof-object? char))))
          (loop (cons char chars)
                (sub1 max-chunk-size)))
        (and (pair? chars)
             (reverse-list->string chars)))))

(define (char-seq-cursor x max-chunk-size)
  (cond ((string? x)
         (make-char-seq-cursor x 0 end-of-char-seq-cursor))
        ((input-port? x)
         (let loop ()
           (make-char-seq-cursor (read-chunk x max-chunk-size) 0 (delay (loop)))))
        (else (error "Unable to convert object to char-seq-cursor" x))))

(define (char-seq-cursor-next csc)
  (force (csc-next csc)))

(define (char-seq-cursor-next* csc)
  (let ((next (char-seq-cursor-next csc)))
    (and (csc-buffer next) next)))

(define (char-seq-cursor-end? csc)
  (let ((buf (csc-buffer csc)))
    (or (not buf)
        (and (= (csc-pos csc) (string-length buf))
             (not (csc-buffer (char-seq-cursor-next csc)))))))

(define (char-seq-cursor-chunk csc)
  (and-let* ((buf (csc-buffer csc))
             (pos (csc-pos csc)))
    (substring/shared buf pos)))

(define (char-seq-cursor-skip csc n)
  (let loop ((csc csc)
             (n n))
    (and-let* ((buf (csc-buffer csc))
               (pos (csc-pos csc))
               (len (- (string-length buf) pos)))
      (if (> len n)
          (make-char-seq-cursor buf (+ pos n) (csc-next csc))
          (loop (char-seq-cursor-next csc)
                (- n len))))))

(define (display-char-seq-cursor csc out)
  (display "#<char-seq-cursor" out)
  (let ((buf (csc-buffer csc)))
    (if buf
        (let* ((pos (csc-pos csc))
               (len (string-length buf))
               (max-len 30)
               (truncate? (> len max-len))
               (end (if truncate?
                        (+ pos max-len)
                        len)))
          (display " " out)
          (write (substring/shared buf pos end) out)
          (when (or truncate?
                    (csc-buffer (char-seq-cursor-next csc)))
            (display " ..." out)))
        (display "-end" out)))
  (display ">" out))

(cond-expand
  ((or chicken-5 chicken-6)
   (set-record-printer! char-seq-cursor-type
     display-char-seq-cursor))
  (else
   (define-record-printer (char-seq-cursor-type csc out)
     (display-char-seq-cursor csc out))))
