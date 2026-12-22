(import srfi-1 srfi-4 blas test)

(define (zeros m n)
  (let ((size (* m n)))
    (list->f64vector (list-tabulate size (lambda (i) 0.0)))))

(define (ones m n)
  (let ((size (* m n)))
    (list->f64vector (list-tabulate size (lambda (i) 1.0)))))

(define order RowMajor)

(define asym  (f64vector 1 2 3 2 1 3 3 3 1))
(define vsym  (f64vector 9 10 11))

(define j (f64vector 440.0 1112.0 1784.0 2456.0))
(define h (f64vector 110.0 278.0 446.0 614.0)) 
  

;; Test cases for BLAS icopy procedures
;; These test the icopy-wrapper macro generated functions

(import srfi-1 srfi-4 blas test)

(test-group "BLAS icopy procedures test"

  ;; Basic sicopy tests (single precision float)
  (test-group "sicopy basic functionality"
    
    (test "sicopy - basic copy"
          (f32vector 1.0 2.0 3.0)
          (sicopy 3 (f32vector 1.0 2.0 3.0 4.0 5.0)))
    
    (test "sicopy - with destination vector"
          (f32vector 1.0 2.0 3.0 0.0 0.0)
          (let ((dest (make-f32vector 5 0.0)))
            (sicopy 3 (f32vector 1.0 2.0 3.0 4.0 5.0) #:y dest)
            dest))
    
    (test "sicopy - with offsetX"
          (f32vector 3.0 4.0)
          (sicopy 2 (f32vector 1.0 2.0 3.0 4.0 5.0) #:offsetX 2))
    
    (test "sicopy - with offsetX and offsetY"
          (f32vector 0.0 0.0 3.0 4.0 0.0)
          (let ((dest (make-f32vector 5 0.0)))
            (sicopy 2 (f32vector 1.0 2.0 3.0 4.0 5.0) #:y dest #:offsetX 2 #:offsetY 2)
            dest))
    
    (test "sicopy - with increments"
          (f32vector 1.0 3.0 5.0)
          (sicopy 3 (f32vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0) #:offsetX 0 #:offsetY 0 #:incX 2))
    
    (test "sicopy - with all parameters"
          (f32vector 0.0 2.0 0.0 4.0 0.0)
          (let ((dest (make-f32vector 5 0.0)))
            (sicopy 2 (f32vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0) #:y dest #:offsetX 1 #:offsetY 1 #:incX 2 #:incY 2)
            dest))

    (test "sicopy - (incX=4)"
          (f32vector 0.0 2.0 0.0 6.0 0.0)
          (let ((dest (make-f32vector 5 0.0)))
            (sicopy 2 (f32vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0) #:y dest #:offsetX 1 #:offsetY 1 #:incX 4 #:incY 2)
            dest))
  )

  ;; Basic dicopy tests (double precision float)
  (test-group "dicopy basic functionality"
    
    (test "dicopy - basic copy"
          (f64vector 1.0 2.0 3.0)
          (dicopy 3 (f64vector 1.0 2.0 3.0 4.0 5.0)))
    
    (test "dicopy - with destination vector"
          (f64vector 1.0 2.0 3.0 0.0 0.0)
          (let ((dest (make-f64vector 5 0.0)))
            (dicopy 3 (f64vector 1.0 2.0 3.0 4.0 5.0) #:y dest)
            dest))
    
    (test "dicopy - n = 2 with offsetX 2"
          (f64vector 3.0 4.0)
          (dicopy 2 (f64vector 1.0 2.0 3.0 4.0 5.0) #:offsetX 2))
    
    (test "dicopy - n = 4 with offsetX 2 and offsetY 2"
          (f64vector 6.0 5.0 3.0 4.0)
          (let ((out (f64vector 6.0 5.0 4.0 3.0)))
            (dicopy 2 (f64vector 1.0 2.0 3.0 4.0 5.0) #:y out #:offsetX 2 #:offsetY 2)))
    
    (test "dicopy - with offsetX and offsetY"
          (f64vector 0.0 0.0 3.0 4.0 0.0)
          (let ((dest (make-f64vector 5 0.0)))
            (dicopy 2 (f64vector 1.0 2.0 3.0 4.0 5.0) #:y dest #:offsetX 2 #:offsetY 2)
            dest))
    
    (test "dicopy - with increments"
          (f64vector 1.0 3.0 5.0)
          (dicopy 3 (f64vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0) #:offsetX 0 #:offsetY 0 #:incX 2))
  )

  ;; Complex number tests (cicopy - single precision complex)
  (test-group "cicopy complex functionality"
    
    (test "cicopy - basic complex copy"
          (f32vector 1.0 2.0 3.0 4.0 5.0 6.0)
          (cicopy 3 (f32vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)))
    
    (test "cicopy - with offsetX for complex"
          (f32vector 3.0 4.0 5.0 6.0)
          (cicopy 2 (f32vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0) #:offsetX 1))
    
    (test "cicopy - with destination and offsets"
          (f32vector 0.0 0.0 0.0 0.0 3.0 4.0 5.0 6.0 0.0 0.0)
          (let ((dest (make-f32vector 10 0.0)))
            (cicopy 2 (f32vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0) #:y dest #:offsetX 1 #:offsetY 2)
            dest))
  )

  ;; Complex number tests (zicopy - double precision complex)  
  (test-group "zicopy complex functionality"
    
    (test "zicopy - basic complex copy"
          (f64vector 1.0 2.0 3.0 4.0 5.0 6.0)
          (zicopy 3 (f64vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)))
    
    (test "zicopy - with offsetX for complex"
          (f64vector 3.0 4.0 5.0 6.0)
          (zicopy 2 (f64vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0) #:offsetX 1))
  )

  ;; Edge cases
  (test-group "icopy edge cases"
    
    (test "sicopy - zero elements"
          (f32vector)
          (sicopy 0 (f32vector 1.0 2.0 3.0)))
    
    (test "dicopy - single element"
          (f64vector 5.0)
          (dicopy 1 (f64vector 1.0 2.0 3.0 4.0 5.0) #:offsetX 4))
    
    (test "sicopy - at end of vector"
          (f32vector 5.0)
          (sicopy 1 (f32vector 1.0 2.0 3.0 4.0 5.0) #:offsetX 4))
  )

  ;; Error condition tests
  (test-group "icopy error conditions"
    
    (test-error "sicopy - negative offsetX"
                (sicopy 3 (f32vector 1.0 2.0 3.0 4.0 5.0) #:offsetX -1))
    
    (test-error "dicopy - offsetX >= vector length"
                (dicopy 2 (f64vector 1.0 2.0 3.0) #:offsetX 3))
    
    (test-error "sicopy - n too large for remaining elements"
                (sicopy 3 (f32vector 1.0 2.0 3.0 4.0 5.0) #:offsetX 3))
    
    (test-error "dicopy - offsetY >= destination length"
                (let ((dest (make-f64vector 3)))
                  (dicopy 2 (f64vector 1.0 2.0 3.0 4.0 5.0) #:y dest #:offsetX 0 #:offsetY 3)))
    
    (test-error "cicopy - n too large for complex vector"
                (cicopy 5 (f32vector 1.0 2.0 3.0 4.0 5.0 6.0)))
    
    (test-error "zicopy - offsetX beyond complex vector bounds"
                (zicopy 2 (f64vector 1.0 2.0 3.0 4.0) #:offsetX 3))
  )

  ;; Performance and stress tests
  (test-group "icopy stress tests"
    
    (test "sicopy - large vector copy"
          1000
          (let ((large-vec (list->f32vector (iota 1000))))
            (f32vector-length (sicopy 1000 large-vec))))
    
    (test "dicopy - large offset copy"
          100
          (let ((large-vec (list->f64vector (iota 1000))))
            (f64vector-length (dicopy 100 large-vec #:offsetX 500))))
    
    (test "cicopy - large complex copy"
          500
          (let ((large-complex (make-f32vector 2000 1.0)))
            (/ (f32vector-length (cicopy 500 large-complex)) 2)))
  )

  ;; Increment behavior tests
  (test-group "icopy increment behavior"

              (test "sicopy - positive increment source"
                    (f32vector 1.0 3.0 5.0)
                    (sicopy 3 (f32vector 1.0 2.0 3.0 4.0 5.0 6.0 7.0) #:offsetX 0 #:offsetY 0 #:incX 2))
    
              (test "dicopy - positive increment dest"  
                    (f64vector 1.0 0.0 2.0 0.0 3.0)
                    (let ((dest (make-f64vector 5 0.0)))
                      (dicopy 3 (f64vector 1.0 2.0 3.0) #:y dest #:offsetX 0 #:offsetY 0 #:incX 1 #:incY 2)
                      dest))
              
    (test-error "sicopy - negative increment source"
          (sicopy 3 (f32vector 1.0 2.0 3.0 4.0 5.0) #:offsetX 4 #:offsetY 0 #:incX -2))
    
    (test-error "dicopy - negative increment dest"  
          (let ((dest (make-f64vector 5 0.0)))
            (dicopy 3 (f64vector 1.0 2.0 3.0) #:y dest #:offsetX 0 #:offsetY 4 #:incX 1 #:incY -2)
            dest))
    
    (test "sicopy - mixed increments"
          (f32vector 0.0 1.0 0.0 3.0 0.0)
          (let ((dest (make-f32vector 5 0.0)))
            (sicopy 2 (f32vector 1.0 2.0 3.0 4.0 5.0) #:y dest #:offsetX 0 #:offsetY 1 #:incX 2 #:incY 2)
            dest))
    )

  (test-group "icopy bounds checking edge cases"
  
              (test-error "sicopy - increment causes out of bounds access"
                          (sicopy 3 (f32vector 1.0 2.0 3.0 4.0 5.0) #:offsetX 0 #:offsetY 0 #:incX 3)) ; incX=3, last access at 0+2*3=6 >= 5
  
              (test-error "dicopy - negative offsetY"
                          (let ((dest (make-f64vector 5)))
                            (dicopy 2 (f64vector 1.0 2.0 3.0) #:y dest #:offsetX 0 #:offsetY -1)))
  
              (test-error "sicopy - destination too small due to offsetY"
                          (let ((small-dest (make-f32vector 3)))
                            (sicopy 2 (f32vector 1.0 2.0 3.0) #:y small-dest #:offsetX 0 #:offsetY 2))) ; offsetY=2, need positions 2,3 but vector only has 0,1,2
              )
  )

(test-group "BLAS Level 1 Tests"

  ;; Helper function for approximate floating point comparison
  (define (approx-equal? a b tolerance)
    (< (abs (- a b)) tolerance))

  (define (f32vector-approx-equal? v1 v2 tolerance)
    (and (= (f32vector-length v1) (f32vector-length v2))
         (let loop ((i 0))
           (cond
             ((= i (f32vector-length v1)) #t)
             ((not (approx-equal? (f32vector-ref v1 i) (f32vector-ref v2 i) tolerance)) #f)
             (else (loop (+ i 1)))))))

  (define (f64vector-approx-equal? v1 v2 tolerance)
    (and (= (f64vector-length v1) (f64vector-length v2))
         (let loop ((i 0))
           (cond
             ((= i (f64vector-length v1)) #t)
             ((not (approx-equal? (f64vector-ref v1 i) (f64vector-ref v2 i) tolerance)) #f)
             (else (loop (+ i 1)))))))

  ;; Test daxpy, ddot
  (test-group "AXPY routines (alpha*x + y)"
    
    (test "saxpy - single precision"
          (f32vector 7.0 10.0 13.0 16.0)
          (saxpy 4 2.0 (f32vector 1.0 2.0 3.0 4.0) (f32vector 5.0 6.0 7.0 8.0)))
    
    (test "daxpy - double precision"
          (f64vector 440.0 1112.0 1784.0 2456.0)
          (daxpy 4 4.0 h (zeros 4 1)))
    
    (test "daxpy - with existing y values"
          (f64vector 111.0 280.0 449.0 618.0)
          (daxpy 4 1.0 h (f64vector 1.0 2.0 3.0 4.0)))
    
    ;; Complex AXPY tests
    (test "caxpy - complex single precision"
          (f32vector 3.0 12.0 7.0 14.0)
          (caxpy 2 (f32vector 2.0 0.0) (f32vector 1.0 2.0 3.0 4.0) (f32vector 1.0 8.0 1.0 6.0)))
    
    (test "zaxpy - complex double precision"
          (f64vector 3.0 12.0 7.0 14.0)
          (zaxpy 2 (f64vector 2.0 0.0) (f64vector 1.0 2.0 3.0 4.0) (f64vector 1.0 8.0 1.0 6.0)))
  )

  ;; DOT product tests  
  (test-group "DOT product routines"
    
    (test "sdot - single precision"
          30.0
          (sdot 4 (f32vector 1.0 2.0 3.0 4.0) (f32vector 1.0 2.0 3.0 4.0)))
    
    (test "ddot - double precision (existing test enhanced)"
          2661184.0
          (ddot 4 j h))
    
    (test "ddot - simple case"
          35.0
          (ddot 3 (f64vector 2.0 3.0 4.0) (f64vector 4.0 5.0 3.0)))
    
    ;; Complex dot products return results in provided output vector
    (test "cdotu - complex unconjugated dot product"
          #t  ; Just test that it completes without error for now
          (let ((result (make-f32vector 4 0.0)))
            (f32vector? (cdotu 2 (f32vector 1.0 2.0 3.0 4.0) (f32vector 1.0 1.0 2.0 2.0)))
            ))
    
    (test "cdotc - complex conjugated dot product"
          #t
          (let ((result (make-f32vector 2 0.0)))
            (f32vector? (cdotc 2 (f32vector 1.0 2.0 3.0 4.0) (f32vector 1.0 1.0 2.0 2.0)))
            ))
    )

  ;; Basic COPY tests
  (test-group "COPY routines"
    
    (test "scopy - single precision basic"
          (f32vector 1.0 2.0 3.0 4.0 5.0)
          (scopy (f32vector 1.0 2.0 3.0 4.0 5.0)))
    
    (test "dcopy - double precision basic"
          (f64vector 1.0 2.0 3.0 4.0 5.0)
          (dcopy (f64vector 1.0 2.0 3.0 4.0 5.0)))
    
    (test "ccopy - complex single precision"
          (f32vector 1.0 2.0 3.0 4.0 5.0 6.0)
          (ccopy (f32vector 1.0 2.0 3.0 4.0 5.0 6.0)))
    
    (test "zcopy - complex double precision"
          (f64vector 1.0 2.0 3.0 4.0 5.0 6.0)
          (zcopy (f64vector 1.0 2.0 3.0 4.0 5.0 6.0)))
  )

  ;; SWAP tests
  (test-group "SWAP routines"
    
    (test "sswap - single precision"
          (values (f32vector 4.0 5.0 6.0) (f32vector 1.0 2.0 3.0))
          (let ((x (f32vector 1.0 2.0 3.0))
                (y (f32vector 4.0 5.0 6.0)))
            (sswap! 3 x y)
            (values x y)))
    
    (test "dswap - double precision"
          (values (f64vector 4.0 5.0 6.0) (f64vector 1.0 2.0 3.0))
          (let ((x (f64vector 1.0 2.0 3.0))
                (y (f64vector 4.0 5.0 6.0)))
            (dswap! 3 x y)
            (values x y)))
    
    (test "cswap - complex single precision"
          (values (f32vector 3.0 4.0 5.0 6.0) (f32vector 1.0 2.0 9.0 10.0))
          (let ((x (f32vector 1.0 2.0 9.0 10.0))
                (y (f32vector 3.0 4.0 5.0 6.0)))
            (cswap! 2 x y)
            (values x y)))
    
    (test "zswap - complex double precision"
          (values (f64vector 3.0 4.0 5.0 6.0) (f64vector 1.0 2.0 9.0 10.0))
          (let ((x (f64vector 1.0 2.0 9.0 10.0))
                (y (f64vector 3.0 4.0 5.0 6.0)))
            (zswap! 2 x y)
            (values x y)))
  )

  ;; SCAL tests (scale vector by constant)
  (test-group "SCAL routines"
    
    (test "sscal - single precision"
          (f32vector 3.0 6.0 9.0 12.0)
          (let ((x (f32vector 1.0 2.0 3.0 4.0)))
            (sscal 4 3.0 x)))
    
    (test "dscal - double precision"
          (f64vector 2.0 4.0 6.0 8.0)
          (let ((x (f64vector 1.0 2.0 3.0 4.0)))
            (dscal 4 2.0 x)))
    
    (test "cscal - complex single precision"
          (f32vector 2.0 4.0 6.0 8.0)  ; (2+0i) * (1+2i) = (2+4i), (2+0i) * (3+4i) = (6+8i)
          (let ((x (f32vector 1.0 2.0 3.0 4.0)))
            (cscal 2 (f32vector 2.0 0.0) x))
          )
    
    (test "zscal - complex double precision"
          (f64vector 2.0 4.0 6.0 8.0)
          (let ((x (f64vector 1.0 2.0 3.0 4.0)))
            (zscal 2 (f64vector 2.0 0.0) x))
          )
  )

  ;; NRM2 tests (Euclidean norm)
  (test-group "NRM2 routines (Euclidean norm)"
    
    (test "snrm2 - single precision"
          5.0
          (snrm2 2 (f32vector 3.0 4.0)))
    
    (test "dnrm2 - double precision"
          5.0
          (dnrm2 2 (f64vector 3.0 4.0)))
    
    (test "cnrm2 - complex single precision"
          #t  ; Just verify it runs and returns a real number
          (let ((result (cnrm2 2 (f32vector 3.0 4.0 0.0 0.0))))
            (and (real? result) (positive? result))))
    
    (test "znrm2 - complex double precision"
          #t
          (let ((result (znrm2 2 (f64vector 3.0 4.0 0.0 0.0))))
            (and (real? result) (positive? result))))
  )

  ;; ASUM tests (sum of absolute values)
  (test-group "ASUM routines (sum of absolute values)"
    
    (test "sasum - single precision"
          10.0
          (sasum 4 (f32vector 1.0 -2.0 3.0 -4.0)))
    
    (test "dasum - double precision"
          10.0
          (dasum 4 (f64vector 1.0 -2.0 3.0 -4.0)))
    
    (test "casum - complex single precision (sum of |Re| + |Im|)"
          24.0  
          (casum 2 (f32vector 3.0 4.0 5.0 -12.0)))
    
    (test "zasum - complex double precision"
          24.0
          (zasum 2 (f64vector 3.0 4.0 5.0 -12.0)))
  )

  ;; AMAX tests (index of maximum absolute value)
  (test-group "AMAX routines (index of maximum absolute value)"
    
    (test "samax - single precision"
          3  ; Index of element with max absolute value (0-based: element -5.0 at index 3)
          (samax 4 (f32vector 1.0 -2.0 3.0 -5.0)))
    
    (test "damax - double precision"
          2  ; Index of element 4.0 at position 2 (0-based)
          (damax 4 (f64vector 1.0 -2.0 4.0 -3.0)))
    
    (test "camax - complex single precision"
          1  ; Index of complex number with largest magnitude
          (camax 2 (f32vector 1.0 1.0 3.0 4.0)))  
    
    (test "zamax - complex double precision"
          1
          (zamax 2 (f64vector 1.0 1.0 3.0 4.0)))
  )

  ;; ROT tests (Givens rotation)
  (test-group "ROT routines (Givens rotation)"
    
    (test "srot - single precision"
          #t  ; Test that it executes without error
          (let ((x (f32vector 1.0 2.0 3.0))
                (y (f32vector 4.0 5.0 6.0)))
            (srot 3 x y 0.6 0.8)  ; cos=0.6, sin=0.8
            (and (f32vector? x) (f32vector? y))))
    
    (test "drot - double precision"
          #t
          (let ((x (f64vector 1.0 2.0 3.0))
                (y (f64vector 4.0 5.0 6.0)))
            (drot 3 x y 0.6 0.8)
            (and (f64vector? x) (f64vector? y))))
  )

  ;; ROTM tests (modified Givens rotation)
  (test-group "ROTM routines (modified Givens rotation)"
    
    (test "srotm - single precision"
          #t
          (let ((x (f32vector 1.0 2.0 3.0))
                (y (f32vector 4.0 5.0 6.0))
                (param (f32vector -1.0 0.0 0.0 0.0 0.0)))  ; Identity transformation
            (srotm 3 x y param)
            (and (f32vector? x) (f32vector? y))))
    
    (test "drotm - double precision"
          #t
          (let ((x (f64vector 1.0 2.0 3.0))
                (y (f64vector 4.0 5.0 6.0))
                (param (f64vector -1.0 0.0 0.0 0.0 0.0)))
            (drotm 3 x y param)
            (and (f64vector? x) (f64vector? y))))
  )

  ;; Test increments and offsets with iaxpy variants
  (test-group "IAXPY routines (with increments and offsets)"
    
    (test "siaxpy - single precision with offsets"
          (f32vector 2.0 4.0 6.0 8.0 0.0 0.0)
          (let ((y (make-f32vector 6 0.0)))
            (siaxpy 4 2.0 (f32vector 1.0 2.0 3.0 4.0) y #:incx 1 #:incy 1 #:offx 0 #:offy 0))
          )
    
    (test "diaxpy - double precision with offsets"
          (f64vector 2.0 4.0 6.0 8.0 0.0 0.0)
          (let ((y (make-f64vector 6 0.0)))
            (diaxpy 4 2.0 (f64vector 1.0 2.0 3.0 4.0) y #:incx 1 #:incy 1 #:offx 0 #:offy 0))
          )
  )

  ;; Edge cases and error conditions
  (test-group "Level 1 edge cases"
    
    (test "zero length operations"
          (f32vector 1.0 2.0 3.0)
          (let ((x (f32vector 1.0 2.0 3.0)))
            (sscal 0 5.0 x)  ; Should be no-op
            ))
    
    (test "single element operations"
          (f64vector 10.0)
          (let ((x (f64vector 5.0)))
            (dscal 1 2.0 x))
          )
    
    (test "negative length"
          0.0
          (sdot -1 (f32vector 1.0) (f32vector 1.0)))
  )

  ;; Performance test with larger vectors
  (test-group "Level 1 performance tests"
    
    (test "large vector nrm2"
          #t
          (let* ((n 1000)
                 (large-vec (list->f64vector (make-list n 1.0)))
                 (result (dnrm2 n large-vec)))
            (and (real? result) 
                 (approx-equal? result (sqrt n) 1e-10))))
    
    (test "large vector dot product"
          1000.0
          (let* ((n 1000)
                 (ones-vec (list->f64vector (make-list n 1.0))))
            (ddot n ones-vec ones-vec)))
  )
)

(define order RowMajor)

(define asym  (f64vector 1 2 3 2 1 3 3 3 1))
(define vsym  (f64vector 9 10 11))
   
(define j (f64vector 440.0 1112.0 1784.0 2456.0))
(define g (f64vector 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))
(define h (f64vector 110.0 278.0 446.0 614.0))
(define v (f64vector 9 10 11 12)) 

(test-group "BLAS Level 2 Test"

  (test "dgemv" 
	(f64vector 110.0 278.0 446.0 614.0)
	(dgemv order NoTrans 4 4 1 g v 0 (zeros 4 1))
	)

  (test "dgemv transpose" 
        (f64vector 314.0 356.0 398.0 440.0)
        (dgemv order Trans 4 4 1.0 g v 0.0 (zeros 4 1))
	)
  
  (test "dgemv (2 x 3 matrix)" 
	(f64vector 14.0 32.0)
        (let ((rect-matrix (f64vector 1.0 2.0 3.0   ; column 1: [1,2,3]
                                      4.0 5.0 6.0)) ; column 2: [4,5,6]
              (x-vec (f64vector 1.0 2.0 3.0)))          ; 3x1 vector
          (dgemv RowMajor NoTrans 2 3 1.0 rect-matrix x-vec 0.0 (zeros 2 1))
	))
  
  (test "dgemv (2 x 3 matrix in column-major format)" 
	(f64vector 9.0 12.0)
        (let ((rect-matrix (f64vector 1.0 2.0 3.0   ; column 1: [1,2,3]
                                      4.0 5.0 6.0)) ; column 2: [4,5,6]
              (x-vec (f64vector 1.0 2.0 3.0)))          ; 3x1 vector
          (dgemv ColMajor NoTrans 2 3 1.0 rect-matrix x-vec 0.0 (zeros 2 1))
	))

  (test "dgemv transpose (2 x 3 matrix becomes 3 x 2)" 
	(f64vector 9.0 12.0 15.0)
        (let ((rect-matrix (f64vector 1.0 2.0 3.0   ; column 1: [1,2,3]  
                                      4.0 5.0 6.0)) ; column 2: [4,5,6]
              (x-vec (f64vector 1.0 2.0 3.0)))      ; 3x1 vector
          (dgemv RowMajor Trans 2 3 1.0 rect-matrix x-vec 0.0 (zeros 3 1)))
	)
  
  (test "dsymv" 
	(f64vector 62.0 61.0 68.0)
	(dsymv order Upper 3 1.0 asym vsym 0.0 (zeros 3 1))
	)

  (test "dsyr" 
	(f64vector 81 90 99 108 0 100 110 120 0 0 121 132 0 0 0 144)
	(dsyr order Upper 4 1.0 v (zeros 4 4)) 
	)

  (test "dger"
	(f64vector 48401.0 122321.0 196241.0 270161.0 122321.0
			 309137.0 495953.0 682769.0 196241.0 495953.0 795665.0 1095377.0 
			 270161.0 682769.0 1095377.0 1507985.0)
	(dger order 4 4 1.0 j h (ones 4 4))
	) 
  )

(define order RowMajor)

(define asym  (f64vector 1 2 3 2 1 3 3 3 1))

(define a (f64vector 1 2 3 4 5 6 7 8))
(define b (f64vector 1 2 3 4 5 6 7 8 9 10 11 12))
(define c (f64vector 9 10 11 12 13 14 15 16))
(define d (f64vector 70.0 80.0 90.0 158.0 184.0 210.0)) 

(test-group "BLAS Level 3 Test"

   (test "dgemm" 
	 (f64vector 70.0 80.0 90.0 158.0 184.0 210.0)
	 (dgemm order NoTrans NoTrans 2 3 4 1.0 a b 0.0 (zeros 2 3))
	 )
   
   (test "dgemm transpose" 
	 (f64vector 860.0 1088.0 1316.0 1544.0 1000.0 1264.0 1528.0 1792.0 1140.0 1440.0 1740.0 2040.0)
	 (dgemm order Trans NoTrans 3 4 2 1.0 d a 0.0 (zeros 3 4))
	 )

   (test "dsymm" 
	 (f64vector 38.0 44.0 50.0 56.0 34.0 40.0 46.0 52.0 27.0 34.0 41.0 48.0)
	 (dsymm order Left Upper 3 4 1.0 asym b 0.0 (zeros 3 4))
	 )

   (test "dsyrk" 
	 (f64vector 30.0 70.0 0.0 174.0)
	 (dsyrk order Upper NoTrans 2 4 1.0 a 0.0 (zeros 2 2))
	 )

   (test "dsyrk transpose"
	 (f64vector 26.0 32.0 38.0 44.0 0.0 40.0 48.0 56.0 0.0 0.0 58.0 68.0 0.0 0.0 0.0 80.0)
	 (dsyrk order Upper Trans 4 2 1.0 a 0.0 (zeros 4 4))
	 )

   (test "dsyr2k" 
	 (f64vector 220.0 428.0 0.0 764.0)
	 (dsyr2k order Upper NoTrans 2 4 1.0 a c 0.0 (zeros 2 2))
	 )
)


(test-exit)
