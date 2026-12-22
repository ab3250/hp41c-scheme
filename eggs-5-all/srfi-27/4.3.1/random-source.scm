;;;; random-source.scm
;;;; Kon Lovett, Apr '26
;;;; Kon Lovett, Sep '23
;;;; Kon Lovett, Oct '09

(module random-source

(;export
  *make-random-source
  random-source? check-random-source error-random-source
  *random-source-name
  *random-source-documentation
  *random-source-log2-period
  *random-source-maximum-range
  *random-source-entropy-source *random-source-entropy-source-set!
  @random-source-constructor
  @random-source-state-ref @random-source-state-set!
  @random-source-randomize! @random-source-pseudo-randomize!
  @random-source-make-integers @random-source-make-reals
  ;
  registered-random-sources
  registered-random-source
  unregister-random-source
  register-random-source!)

(import
  scheme
  (chicken base)
  (chicken type)
  (only (srfi 1) alist-cons alist-delete!)
  (only type-checks-basic define-check+error-type)
  (only type-checks-structured check-procedure)
  (only type-checks-atoms check-symbol)
  source-registration)

;;;

(include-relative "srfi-27-common-types")

(: *make-random-source ((-> random-source) random-source-name string real real
                        random-source-entropy-source
                        (or false (-> random-source-state)) (or false (random-source-state -> void))
                        (entropy-source -> void) (integer integer -> void)
                        (-> random-integer-function) (real -> random-real-function)
                        -> random-source))
(: random-source? (* -> boolean : random-source))
(: check-random-source ((or false symbol string) * #!optional (or symbol string) -> random-source))
(: error-random-source ((or false symbol string) * #!optional (or symbol string) -> void))
(: @random-source-constructor (random-source -> (-> random-source)))
(: *random-source-name (random-source -> random-source-name))
(: *random-source-documentation (random-source -> string))
(: *random-source-log2-period (random-source -> real))
(: *random-source-maximum-range (random-source -> real))
(: *random-source-entropy-source (random-source -> random-source-entropy-source))
(: *random-source-entropy-source-set! (random-source random-source-entropy-source -> void))
(: @random-source-state-ref (random-source -> (or false (-> random-source-state))))
(: @random-source-state-set! (random-source -> (or false (random-source-state -> void))))
(: @random-source-randomize! (random-source -> (entropy-source -> void)))
(: @random-source-pseudo-randomize! (random-source -> (integer integer -> void)))
(: @random-source-make-integers (random-source -> (-> random-integer-function)))
(: @random-source-make-reals (random-source -> (real -> random-real-function)))

(: registered-random-sources (-> (list-of random-source)))
(: registered-random-source (random-source-name -> (or false random-source)))
(: unregister-random-source (random-source-name -> void))
(: register-random-source! (random-source-name (-> random-source) -> void))

;;;

;;

(define-record-type random-source
  (*make-random-source
    ctor
    name docu
    log2. maxrng
    es
    state-ref state-set!
    randomize! pseudo-randomize!
    make-integers make-reals)
  random-source?
  (ctor               @random-source-constructor)
  (name               *random-source-name)
  (docu               *random-source-documentation)
  (log2.              *random-source-log2-period)
  (maxrng             *random-source-maximum-range)
  (es                 *random-source-entropy-source *random-source-entropy-source-set!)
  (state-ref          @random-source-state-ref)
  (state-set!         @random-source-state-set!)
  (randomize!         @random-source-randomize!)
  (pseudo-randomize!  @random-source-pseudo-randomize!)
  (make-integers      @random-source-make-integers)
  (make-reals         @random-source-make-reals) )

(define-check+error-type random-source)

;; Random Source Constructor Registry

(define registered-random-sources)
(define registered-random-source)
(define unregister-random-source)
(define register-random-source!)
(let ((+reg+ (make-source-registration 'random-source '())))

  (set! registered-random-sources
    (lambda ()
      ((@source-registration-key +reg+))))

  (set! registered-random-source
    (lambda (name)
      ((@source-registration-ref +reg+) name)))

  (set! unregister-random-source
    (lambda (name)
      ((@source-registration-deref! +reg+) name)))

  (set! register-random-source!
    (lambda (name ctor)
      ((@source-registration-register! +reg+) name ctor))) )

) ;module random-source
