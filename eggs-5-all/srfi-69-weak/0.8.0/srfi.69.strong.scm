;;; srfi.69.strong.scm - Optional non-standard extensions
;
; Copyright (c) 2008-2021, The Chicken Team
; Copyright (c) 2000-2007, Felix L. Winkelmann
; All rights reserved.
;
; Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following
; conditions are met:
;
;   Redistributions of source code must retain the above copyright notice, this list of conditions and the following
;     disclaimer.
;   Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following
;     disclaimer in the documentation and/or other materials provided with the distribution.
;   Neither the name of the author nor the names of its contributors may be used to endorse or promote
;     products derived from this software without specific prior written permission.
;
; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS
; OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY
; AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR
; CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
; CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
; SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
; THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR
; OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
; POSSIBILITY OF SUCH DAMAGE.

(declare
  (bound-to-procedure
    ##sys#slot ##sys#setslot ##sys#setislot ##sys#size))

(module (srfi 69 strong)

(;export
  make-hash-table
  hash-table?
  hash-table-size
  hash-table-equivalence-function
  hash-table-hash-function
  hash-table-min-load
  hash-table-max-load
  hash-table-weak-keys
  hash-table-weak-values
  hash-table-has-initial? hash-table-initial
  hash-table-empty?
  hash-table-copy hash-table-empty-copy
  hash-table-update!
  hash-table-update!/default
  hash-table-set!
  hash-table-intern!
  hash-table-ref
  hash-table-ref/default
  hash-table-exists?
  hash-table-delete!
  hash-table-remove!
  hash-table-pop!
  hash-table-clear!
  hash-table-merge!
  hash-table-merge
  hash-table-clean!
  hash-table->alist
  alist->hash-table
  hash-table->plist
  plist->hash-table
  hash-table-keys
  hash-table-values
  hash-table-key-vector
  hash-table-value-vector
  hash-table-find
  hash-table-count
  hash-table-all!
  hash-table-union!
  hash-table-intersection!
  hash-table-difference!
  hash-table-xor!
  hash-table-fold
  hash-table-for-each
  hash-table-map
  hash-table-walk)

(import (scheme)
        (chicken base)
        (chicken fixnum)
        (chicken type)
        (only (chicken platform) register-feature!)
        (only (chicken random) pseudo-random-integer)
        (only (chicken format) sprintf))
(import (only (srfi 69 hash) wrap-hash/std))
;prefixing helps ensure <exporting-module>#<imported-name>
(import (prefix (srfi 69 record) im:))

(register-feature! 'srfi-69)

;;; Naming Conventions:

;; %foo - inline primitive
;; %%foo - local inline (no such thing but at least it looks different)
;; $foo - local macro
;; *foo - local unchecked variant of a checked procedure
;; ##sys#foo - public, but undocumented, un-checked procedure
;; foo - public checked procedure

;;; Hash-Tables:

(define-constant *mod-ht-kind* 'strong)

(include-relative "srfi.69.support.incl")

(define (entry-object-ctor wk? wv?) cons)

;; SRFI-69 & SRFI-90'ish.
;;
;; Argument list is the pattern
;;
;; (make-hash-table #!optional test hash size
;;                  #!key test hash size initial
;;                        min-load max-load weak-keys weak-values)
;;
;; where a keyword argument takes precedence over the corresponding optional
;; argument. Keyword arguments MUST come after optional & required
;; arugments.
;;
;; Wish DSSSL (extended) argument list processing Did-What-I-Want (DWIW).

(define (make-hash-table . args)
  (receive (test hash size min-load max-load weak-keys weak-values initial)
           (apply im:eval-make-hash-table-args args)
    ; Seek weakness elsewhere (FIXME issue w/ common SRFI-69 ctor)
    (when (or weak-keys weak-values)
      (warning 'make-hash-table "weak references unsupported, strong only")
      ;reset - unsupported
      (set! weak-keys #f)
      (set! weak-values #f) )
    (im:*make-hash-table wrap-hash/std entry-object-ctor
                         test hash size min-load max-load
                         weak-keys weak-values initial
                         *mod-ht-kind*) ) )

;; Hash-Table Predicate:

(define (hash-table? obj)
  (and (im:hash-table? obj)
       (eq? *mod-ht-kind* (%ht-kind obj))) )

;; Hash-Table Properties:

(define hash-table-size im:hash-table-size)
(define hash-table-equivalence-function im:hash-table-equivalence-function)
(define hash-table-hash-function im:hash-table-hash-function)
(define hash-table-min-load im:hash-table-min-load)
(define hash-table-max-load im:hash-table-max-load)
(define hash-table-weak-keys im:hash-table-weak-keys)
(define hash-table-weak-values im:hash-table-weak-values)
(define hash-table-has-initial? im:hash-table-has-initial?)
(define hash-table-initial im:hash-table-initial)
;never thread-safe, always mutable, no comparator, no ephemeronm
;(define hash-table-thread-safe? im:hash-table-thread-safe?)
;(define hash-table-mutable? im:hash-table-mutable?)
;(define hash-table-ephemeral-keys? im:hash-table-ephemeral-keys?)
;(define hash-table-ephemeral-values? im:hash-table-ephemeral-values?)
(define hash-table-empty? im:hash-table-empty?)

;; hash-table-rehash!:

(define (hash-table-rehash! ht vec1 vec2 hash)
  (let ([len1 (%vector-length vec1)]
        [len2 (%vector-length vec2)] )
    (do ([i 0 (fx+ i 1)])
        [(fx>= i len1)]
      (let loop ([bucket (%vector-ref vec1 i)])
        (unless (null? bucket)
          (let* ([pare (%car bucket)]
                 [key (%car pare)]
                 [hshidx (hash key len2)] )
            (%vector-set! vec2 hshidx
                          (cons (cons key (%cdr pare)) (%vector-ref vec2 hshidx)))
            (loop (%cdr bucket)) ) ) ) ) ) )

;; hash-table-copy:

(define *hash-table-copy
  (let ((make-vector make-vector))
    (lambda (ht)
      (let* ((vec1 (%ht-vector ht))
             (len (%vector-length vec1))
             (vec2 (make-vector len '())) )
        (do ((i 0 (fx+ i 1)))
            ((fx>= i len)
             (im:**make-hash-table
              (%ht-equivalence-function ht) (%ht-hash-function ht)
              len
              (%ht-min-load ht) (%ht-max-load ht)
              (%ht-weak-keys ht) (%ht-weak-values ht)
              (%ht-initial ht)
              (%ht-kind ht)
              vec2 (%ht-hash ht) (%ht-size ht) (%ht-make-entry ht)) )
          (%vector-set! vec2 i
                        (let copy-loop ((bucket (%vector-ref vec1 i)))
                          (if (null? bucket)
                              '()
                              (let ((pare (%car bucket)))
                                (cons (cons (%car pare) (%cdr pare))
                                      (copy-loop (%cdr bucket))))))) ) ) ) ) )

(define (hash-table-copy ht)
  ;mutable? is always #t
  (*hash-table-copy (%check-hash-table/kind 'hash-table-copy ht)) )

(define (hash-table-empty-copy ht)
  (im:*hash-table-empty-copy (%check-hash-table/kind 'hash-table-empty-copy ht)) )

;; hash-table-update!:
;;
;; This one was suggested by Sven Hartrumpf (and subsequently added in SRFI-69).
;; Modified for ht props min & max load.

(define hash-table-update!
  (let ([core-eq? eq?] )
    (lambda (ht key func
                #!optional
                (thunk
                 (let ([thunk (%ht-initial ht)])
                   (or thunk
                       (lambda ()
                         (##sys#signal-hook
                          #:access-error
                          'hash-table-update!
                          "hash-table does not contain key" key ht))))))
      (%check-hash-table/kind 'hash-table-update! ht)
      (%check-closure 'hash-table-update! func)
      (%check-closure 'hash-table-update! thunk)
      (let* ([hash (%ht-hash ht)]
             [test (%ht-equivalence-function ht)]
             [vec (%ht-vector ht)]
             [len (%vector-length vec)]
             [newsiz (fx+ (%ht-size ht) 1)]
             [hshidx (hash key len)]
             [bucket0 (%vector-ref vec hshidx)] )
        (if (eq? core-eq? test)
            ; Fast path (eq? is rewritten by the compiler):
            (let loop ([bucket bucket0])
              (if (null? bucket)
                  (let ([val (func (thunk))])
                    (%vector-set! vec hshidx (cons (cons key val) bucket0))
                    (hash-table-check-resize! ht newsiz hash-table-rehash!)
                    (%ht-size-set! ht newsiz)
                    val )
                  (let ([pare (%car bucket)])
                     (if (eq? key (%car pare))
                         (let ([val (func (%cdr pare))])
                           (%set-cdr! pare val)
                           val)
                         (loop (%cdr bucket)) ) ) ) )
            ; Slow path
            (let loop ([bucket bucket0])
              (if (null? bucket)
                  (let ([val (func (thunk))])
                    (%vector-set! vec hshidx (cons (cons key val) bucket0))
                    (hash-table-check-resize! ht newsiz hash-table-rehash!)
                    (%ht-size-set! ht newsiz)
                    val )
                  (let ([pare (%car bucket)])
                     (if (test key (%car pare))
                         (let ([val (func (%cdr pare))])
                           (%set-cdr! pare val)
                           val )
                         (loop (%cdr bucket)) ) ) ) ) ) ) ) ) )

;Note that use of identity better than overhead of a truthy if.

(define *hash-table-update!/default
  (let ([core-eq? eq?])
    (lambda (ht key func def)
      (let* ([hash (%ht-hash ht)]
             [test (%ht-equivalence-function ht)]
             [vec (%ht-vector ht)]
             [len (%vector-length vec)]
             [newsiz (fx+ (%ht-size ht) 1)]
             [hshidx (hash key len)]
             [bucket0 (%vector-ref vec hshidx)] )
        (if (eq? core-eq? test)
            ; Fast path (eq? is rewritten by the compiler):
            (let loop ([bucket bucket0])
              (if (null? bucket)
                  (let ([val (func def)])
                    (%vector-set! vec hshidx (cons (cons key val) bucket0))
                    (hash-table-check-resize! ht newsiz hash-table-rehash!)
                    (%ht-size-set! ht newsiz)
                    val )
                  (let ([pare (%car bucket)])
                     (if (eq? key (%car pare))
                         (let ([val (func (%cdr pare))])
                           (%set-cdr! pare val)
                           val)
                         (loop (%cdr bucket)) ) ) ) )
            ; Slow path
            (let loop ([bucket bucket0])
              (if (null? bucket)
                  (let ([val (func def)])
                    (%vector-set! vec hshidx (cons (cons key val) bucket0))
                    (hash-table-check-resize! ht newsiz hash-table-rehash!)
                    (%ht-size-set! ht newsiz)
                    val )
                  (let ([pare (%car bucket)])
                     (if (test key (%car pare))
                         (let ([val (func (%cdr pare))])
                           (%set-cdr! pare val)
                           val )
                         (loop (%cdr bucket)) ) ) ) ) ) ) ) ) )

(define (hash-table-update!/default ht key func def)
  (*hash-table-update!/default
   (%check-hash-table/kind 'hash-table-update!/default ht)
   key
   (%check-closure 'hash-table-update!/default func)
   def) )

(define hash-table-set!
  (let ([core-eq? eq?])
    (lambda (ht key val . args)
      (%check-hash-table/kind 'hash-table-set! ht)
      (if (not (null? args))
          ;then hope correct plist cause crappy error
          (%plist-for-each (cut *hash-table-update!/default ht <> identity <>)
                           `(,key ,val ,@args))
          ;else fast path (k v : * *)
          (let* ([hash (%ht-hash ht)]
                 [test (%ht-equivalence-function ht)]
                 [vec (%ht-vector ht)]
                 [len (%vector-length vec)]
                 [newsiz (fx+ (%ht-size ht) 1)]
                 [hshidx (hash key len)]
                 [bucket0 (%vector-ref vec hshidx)] )
            (if (eq? core-eq? test)
                ; Fast path (eq? is rewritten by the compiler):
                (let loop ([bucket bucket0])
                  (if (null? bucket)
                      (begin
                        (%vector-set! vec hshidx (cons (cons key val) bucket0))
                        (hash-table-check-resize! ht newsiz hash-table-rehash!)
                        (%ht-size-set! ht newsiz) )
                      (let ([pare (%car bucket)])
                         (if (eq? key (%car pare))
                             (%set-cdr! pare val)
                             (loop (%cdr bucket)) ) ) ) )
                ; Slow path
                (let loop ([bucket bucket0])
                  (if (null? bucket)
                      (begin
                        (%vector-set! vec hshidx (cons (cons key val) bucket0))
                        (hash-table-check-resize! ht newsiz hash-table-rehash!)
                        (%ht-size-set! ht newsiz) )
                      (let ([pare (%car bucket)])
                         (if (test key (%car pare))
                             (%set-cdr! pare val)
                             (loop (%cdr bucket)) ) ) ) ) )
              (void) ) ) ) ) )

(define UNIQUE-1 '(UNIQUE-1))
(define (hash-table-intern! ht key failure)
  (*hash-table-update!/default (%check-hash-table/kind 'hash-table-intern! ht)
                               key
                               (lambda (val)
                                 (if (not (eq? val UNIQUE-1)) val
                                     (let ((val (failure)))
                                       (hash-table-set! ht key val)
                                       val ) ) )
                               UNIQUE-1) )

;; Hash-Table Reference:

(define hash-table-ref
  (getter-with-setter
    (let ([core-eq? eq?])
      (lambda (ht key #!optional (def (lambda ()
                                        (##sys#signal-hook #:access-error
                                         'hash-table-ref
                                         "hash-table does not contain key" key ht))))
        (%check-hash-table/kind 'hash-table-ref ht)
        (%check-closure 'hash-table-ref def)
        (let* ([vec (%ht-vector ht)]
               [test (%ht-equivalence-function ht)]
               [hash (%ht-hash ht)]
               [hshidx (hash key (%vector-length vec))] )
          (if (eq? core-eq? test)
              ; Fast path (eq? is rewritten by the compiler):
              (let loop ([bucket (%vector-ref vec hshidx)])
                (if (null? bucket)
                    (def)
                    (let ([pare (%car bucket)])
                      (if (eq? key (%car pare))
                          (%cdr pare)
                          (loop (%cdr bucket)) ) ) ) )
              ; Slow path
              (let loop ([bucket (%vector-ref vec hshidx)])
                (if (null? bucket)
                    (def)
                    (let ([pare (%car bucket)])
                      (if (test key (%car pare))
                          (%cdr pare)
                          (loop (%cdr bucket)) ) ) ) ) ) ) ) )
   hash-table-set!
   "(hash-table-ref ht key . def)") )

(define hash-table-ref/default
  (let ([core-eq? eq?])
    (lambda (ht key def)
      (%check-hash-table/kind 'hash-table-ref/default ht)
      (let* ([vec (%ht-vector ht)]
             [test (%ht-equivalence-function ht)]
             [hash (%ht-hash ht)]
             [hshidx (hash key (%vector-length vec))] )
         (if (eq? core-eq? test)
             ; Fast path (eq? is rewritten by the compiler):
             (let loop ([bucket (%vector-ref vec hshidx)])
               (if (null? bucket)
                   def
                   (let ([pare (%car bucket)])
                     (if (eq? key (%car pare))
                         (%cdr pare)
                         (loop (%cdr bucket)) ) ) ) )
             ; Slow path
             (let loop ([bucket (%vector-ref vec hshidx)])
               (if (null? bucket)
                   def
                   (let ([pare (%car bucket)])
                     (if (test key (%car pare))
                         (%cdr pare)
                         (loop (%cdr bucket)) ) ) ) ) ) ) ) ) )

(define hash-table-exists?
  (let ([core-eq? eq?])
    (lambda (ht key)
      (%check-hash-table/kind 'hash-table-exists? ht)
      (let* ([vec (%ht-vector ht)]
             [test (%ht-equivalence-function ht)]
             [hash (%ht-hash ht)]
             [hshidx (hash key (%vector-length vec))] )
        (if (eq? core-eq? test)
             ; Fast path (eq? is rewritten by the compiler):
             (let loop ([bucket (%vector-ref vec hshidx)])
               (and (not (null? bucket))
                    (let ([pare (%car bucket)])
                      (or (eq? key (%car pare))
                          (loop (%cdr bucket)) ) ) ) )
             ; Slow path
             (let loop ([bucket (%vector-ref vec hshidx)])
               (and (not (null? bucket))
                    (let ([pare (%car bucket)])
                      (or (test key (%car pare))
                          (loop (%cdr bucket)) ) ) ) ) ) ) ) ) )

;; hash-table-delete!:

(define hash-table-delete!
  (let ([core-eq? eq?])
    (lambda (ht key)
      (%check-hash-table/kind 'hash-table-delete! ht)
      (let* ([vec (%ht-vector ht)]
             [len (%vector-length vec)]
             [hash (%ht-hash ht)]
             [hshidx (hash key len)]
             [test (%ht-equivalence-function ht)]
             [newsiz (fx- (%ht-size ht) 1)]
             [bucket0 (%vector-ref vec hshidx)] )
        (if (eq? core-eq? test)
            ; Fast path (eq? is rewritten by the compiler):
            (let loop ([prv #f] [bucket bucket0])
              (and (not (null? bucket))
                   (let ([pare (%car bucket)]
                         [nxt (%cdr bucket)])
                     (if (eq? key (%car pare))
                         (begin
                           (if prv
                               (%set-cdr! prv nxt)
                               (%vector-set! vec hshidx nxt) )
                           (hash-table-check-resize! ht newsiz hash-table-rehash!)
                           (%ht-size-set! ht newsiz)
                           #t )
                         (loop bucket nxt) ) ) ) )
            ; Slow path
            (let loop ([prv #f] [bucket bucket0])
              (and (not (null? bucket))
                   (let ([pare (%car bucket)]
                         [nxt (%cdr bucket)])
                     (if (test key (%car pare))
                         (begin
                           (if prv
                               (%set-cdr! prv nxt)
                               (%vector-set! vec hshidx nxt) )
                           (hash-table-check-resize! ht newsiz hash-table-rehash!)
                           (%ht-size-set! ht newsiz)
                           #t )
                         (loop bucket nxt) ) ) ) ) ) ) ) ) )

;; hash-table-remove!:

(define (hash-table-remove! ht func)
  (%check-hash-table/kind 'hash-table-remove! ht)
  (%check-closure 'hash-table-remove! func)
  (let* ([vec (%ht-vector ht)]
         [len (%vector-length vec)]
         [siz (%ht-size ht)] )
    (do ([i 0 (fx+ i 1)])
        [(fx>= i len)
          (begin
            (hash-table-check-resize! ht siz hash-table-rehash!)
            (%ht-size-set! ht siz))]
      (let loop ([prv #f] [bucket (%vector-ref vec i)])
        (unless (null? bucket)
         (let ([pare (%car bucket)]
               [nxt (%cdr bucket)])
           (when (func (%car pare) (%cdr pare))
             (if prv
                 (%set-cdr! prv nxt)
                 (%vector-set! vec i nxt) )
             (set! siz (fx- siz 1)) )
           (loop bucket nxt) ) ) ) ) ) )

;; hash-table-pop!:

(define hash-table-pop!
  (let ([core-eq? eq?])
    (lambda (ht #!optional (rndint pseudo-random-integer))
      (%check-hash-table/kind 'hash-table-pop! ht)
      (%check-closure 'hash-table-pop! rndint)
      (when (fx= 0 (%ht-size ht))
        (##sys#signal-hook #:access-error 'hash-table-pop!
                                          "hash-table empty" ht) )
      (let* ([vec (%ht-vector ht)]
             [len (%vector-length vec)]
             [hshidx (%ht-vector-first-occupied-index
                      'hash-table-pop! vec (rndint len))]
             [newsiz (fx- (%ht-size ht) 1)]
             [bucket0 (%vector-ref vec hshidx)] )
        (if (null? bucket0)
            ;then error
            (error 'hash-table-pop! "(internal) unexpected empty bucket-chain" hshidx vec)
            ;else take the 1st (pop); there is better sampling but this
            ;reuses what we got
             (let ([pare (%car bucket0)]
                   [nxt (%cdr bucket0)])
               (%vector-set! vec hshidx nxt)
               (hash-table-check-resize! ht newsiz hash-table-rehash!)
               (%ht-size-set! ht newsiz)
               (values (%car pare) (%cdr pare)) ) ) ) ) ) )

;; hash-table-clear!:

(define (hash-table-clear! ht)
  (%check-hash-table/kind 'hash-table-clear! ht)
  (vector-fill! (%ht-vector ht) '())
  (%ht-size-set! ht 0) )

(define (hash-table-clean! ht)
  (%check-hash-table/kind 'hash-table-clean! ht)
  (void) )

;;; Mapping Over Hash-Table Keys & Values:

(define (*hash-table-for-each ht proc)
  (let* ([vec (%ht-vector ht)]
         [len (%vector-length vec)] )
    (do ([i 0 (fx+ i 1)])
        [(fx>= i len)]
      (##sys#for-each (lambda (bucket) (proc (%car bucket) (%cdr bucket)))
                      (%vector-ref vec i)) ) ) )

(define (*hash-table-fold ht func init)
  (let* ([vec (%ht-vector ht)]
         [len (%vector-length vec)] )
    (let loop ([i 0] [acc init])
      (if (fx>= i len)
          acc
          (let fold2 ([bucket (%vector-ref vec i)]
                      [acc acc])
            (if (null? bucket)
                (loop (fx+ i 1) acc)
                (let ([pare (%car bucket)])
                  (fold2 (%cdr bucket)
                         (func (%car pare) (%cdr pare) acc) ) ) ) ) ) ) ) )

;; Hash-Table <-> Association-List | Property-List:

(define (hash-table->alist ht)
  (*hash-table-fold (%check-hash-table/kind 'hash-table->alist ht)
                    (lambda (k v l) (cons (cons k v) l))
                    '()) )

(define (alist->hash-table alist . rest)
  (let ([ht (apply make-hash-table rest)])
    (for-each
     (lambda (x)
       (##sys#check-pair x 'alist->hash-table)
       (*hash-table-update!/default ht (%car x) identity (%cdr x)) )
     (%check-list 'alist->hash-table alist))
    ht ) )

(define (hash-table->plist ht)
  (*hash-table-fold (%check-hash-table/kind 'hash-table->plist ht)
                    (lambda (k v l) (cons k (cons v l)))
                    '()) )

(define (plist->hash-table plist . args)
  (let ((ht (apply make-hash-table args)))
    (apply hash-table-set! ht
                           (%check-list 'plist->hash-table plist))
    ht ) )

;; Hash-Table Keys & Values:

(define (hash-table-keys ht)
  (*hash-table-fold (%check-hash-table/kind 'hash-table-keys ht)
                    (lambda (k v l) (cons k l))
                    '()) )

(define (hash-table-values ht)
  (*hash-table-fold (%check-hash-table/kind 'hash-table-values ht)
                    (lambda (k v l) (cons v l))
                    '()) )

(define (hash-table-key-vector ht)
  (%check-hash-table/kind 'hash-table-key-vector ht)
  (%vector-cursor-vector
    (*hash-table-fold ht
                      (lambda (k v vi)
                        (let ((i (car vi)))
                          (vector-set! (cdr vi) i k)
                          (%vector-cursor-inc! vi)
                          vi ) )
                      (%vector-cursor (make-vector (%ht-size ht))))) )

(define (hash-table-value-vector ht)
  (%check-hash-table/kind 'hash-table-key-vector ht)
  (%vector-cursor-vector
    (*hash-table-fold ht
                      (lambda (k v vi)
                        (let ((i (car vi)))
                          (vector-set! (cdr vi) i v)
                          (%vector-cursor-inc! vi)
                          vi ) )
                      (%vector-cursor (make-vector (%ht-size ht))))) )

(define (hash-table-find ht func failure)
  (%check-hash-table/kind 'hash-table-find ht)
  (%check-closure 'hash-table-find func)
  (%check-closure 'hash-table-find failure)
  (call/cc
    (lambda (return)
      (*hash-table-fold ht
                        (lambda (k v _) (and-let* ((res (func k v))) (return res)))
                        #f)
      (failure) ) ) )

(define (hash-table-count ht pred)
  (%check-closure 'hash-table-count pred)
  (*hash-table-fold (%check-hash-table/kind 'hash-table-count ht)
                    (lambda (k v n) (if (pred k v) (fx+ n 1) n))
                    0) )

(define (hash-table-all! ht func)
  (%check-hash-table/kind 'hash-table-all! ht)
  (%check-closure 'hash-table-all! func)
  (let* ([vec (%ht-vector ht)]
         [len (%vector-length vec)] )
    (let loop ([i 0])
      (unless (fx>= i len)
        (let fold2 ([bucket (%vector-ref vec i)])
          (if (null? bucket)
              (loop (fx+ i 1))
              (let ([pare (%car bucket)])
                (%set-cdr! pare (func (%car pare) (%cdr pare)))
                (fold2 (%cdr bucket) ) ) ) ) ) ) ) )

;; Hash Table Merge:

(define (*hash-table-merge! ht1 ht2)
  (let* ([vec (%ht-vector ht2)]
         [len (%vector-length vec)] )
    (do ([i 0 (fx+ i 1)])
        [(fx>= i len) ht1]
      (do ([lst (%vector-ref vec i) (%cdr lst)])
          [(null? lst)]
        (let ([b (%car lst)])
          (*hash-table-update!/default ht1 (%car b) identity (%cdr b)) ) ) ) ) )

(define (hash-table-merge! ht1 ht2)
  (*hash-table-merge!
   (%check-hash-table/kind 'hash-table-merge! ht1)
   (%check-hash-table/kind 'hash-table-merge! ht2)) )

(define (hash-table-merge ht1 ht2)
  (*hash-table-merge!
   (*hash-table-copy (%check-hash-table/kind 'hash-table-merge ht1))
   (%check-hash-table/kind 'hash-table-merge ht2)) )

;hash-table-exists? too common to add *hash-table-exists?.      (yes)
;hash-table-delete! not too common to add *hash-table-delete!?  (don't bother)
;hash-table-remove! not too common to add *hash-table-delete!?  (don't bother)

(define (hash-table-union! ht1 ht2)
  (*hash-table-merge!
   (%check-hash-table/kind 'hash-table-union! ht1)
   (%check-hash-table/kind 'hash-table-union! ht2))
  #; ;reuse what we have
  (*hash-table-fold
    (%check-hash-table/kind 'hash-table-union! ht2)
    (lambda (k2 v2 ht)
      (unless (hash-table-exists? ht k2)
        (*hash-table-update!/default ht k2 identity v2) )
      ht )
    (%check-hash-table/kind 'hash-table-union! ht1)) )

(define (hash-table-intersection! ht1 ht2)
  #;(%check-hash-table/kind 'hash-table-intersection! ht2)
  (hash-table-remove! ht1 #;(%check-hash-table/kind 'hash-table-intersection! ht1)
                      (lambda (k v) (not (hash-table-exists? ht2 k))))
  ht1 )

(define (hash-table-difference! ht1 ht2)
  #;(%check-hash-table/kind 'hash-table-difference! ht2)
  (hash-table-remove! ht1 #;(%check-hash-table/kind 'hash-table-intersection! ht1)
                      (lambda (k v) (hash-table-exists? ht2 k)))
  ht1 )

(define (hash-table-xor! ht1 ht2)
  (*hash-table-fold
    (%check-hash-table/kind 'hash-table-xor! ht2)
    (lambda (k2 v2 ht)
      (if (hash-table-exists? ht k2)
          (hash-table-delete! ht k2)
          (*hash-table-update!/default ht k2 identity v2) )
      ht )
    (%check-hash-table/kind 'hash-table-xor! ht1)) )

(define (hash-table-fold ht func init)
  (*hash-table-fold
   (%check-hash-table/kind 'hash-table-fold ht)
   (%check-closure 'hash-table-fold func)
   init) )

(define (hash-table-for-each ht proc)
  (*hash-table-for-each
   (%check-hash-table/kind 'hash-table-for-each ht)
   (%check-closure 'hash-table-for-each proc)) )

(define (hash-table-walk ht proc)
  (*hash-table-for-each
   (%check-hash-table/kind 'hash-table-walk ht)
   (%check-closure 'hash-table-walk proc)) )

(define (hash-table-map ht func)
  (%check-closure 'hash-table-map func)
  (*hash-table-fold
   (%check-hash-table/kind 'hash-table-map ht)
   (lambda (k v a) (cons (func k v) a))
   '()) )

) ;module (srfi 69 strong)
