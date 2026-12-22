;;;; rlimit.scm

;; Issues
;;
;; - On many systems rlim_t value is 64 bits & long is 32.

(cond-expand
  ((or cygwin unix)
    #>
    #include <errno.h>
    #include <sys/types.h>
    #include <sys/resource.h>
    <# )
  (windows
    #>
    #include <errno.h>
    typedef unsigned long rlim_t;
    struct rlimit {
      rlim_t	rlim_cur;
      rlim_t	rlim_max;
    };
    #define RLIM_INFINITY -1
    static int getrlimit (int __resource, struct rlimit *__rlp) {
      return -1;
    }
    static int setrlimit (int __resource, const struct rlimit *__rlp) {
      return -1;
    }
    <# )
  (else) )

(module rlimit (rlimit)

(import scheme)
(import (chicken base))
(import (chicken module))
(import (chicken type))
(import (chicken fixnum))
(import (chicken syntax))
(import (chicken foreign))

(: rlimit (fixnum #!optional boolean -> (or fixnum float))) ;value or infinity

;;

(import-for-syntax (only (srfi 13) string-downcase))
(import-for-syntax (only (chicken string) string-translate))

(define-syntax deflimit
  (er-macro-transformer
    (lambda (frm rnm cmp)
      (##sys#check-syntax 'deflimit frm '(_ symbol))
      (let ((?name (cadr frm))
            (_begin (rnm 'begin))
            (_define (rnm 'define))
            (_export (rnm 'export))
            (_int (rnm 'int))
            (_foreign-declare (rnm 'foreign-declare))
            (_define-foreign-variable (rnm 'define-foreign-variable)) )
        (let* ((sname (symbol->string (strip-syntax ?name)))
               (vname (string-translate (string-downcase sname) "_" "/")) )
          `(,_begin
             (,_foreign-declare ,(string-append "#ifndef " sname "\n#define " sname " (-1)\n#endif\n"))
             (,_define-foreign-variable ,?name ,_int)
             (,_export ,(string->symbol vname))
             (,_define ,(string->symbol vname) ,?name) ) ) ) ) ) )

(deflimit RLIMIT_AS)
(deflimit RLIMIT_CORE)
(deflimit RLIMIT_CPU)
(deflimit RLIMIT_DATA)
(deflimit RLIMIT_FSIZE)
(deflimit RLIMIT_LOCKS)
(deflimit RLIMIT_MEMLOCK) ;BSD
(deflimit RLIMIT_MSGQUEUE) ;Linux
(deflimit RLIMIT_NICE) ;Linux
(deflimit RLIMIT_NOFILE)
(deflimit RLIMIT_NPROC) ;BSD
(deflimit RLIMIT_OFILE)
(deflimit RLIMIT_RSS) ;BSD
(deflimit RLIMIT_RTPRIO) ;Linux
(deflimit RLIMIT_RTTIME) ;Linux
(deflimit RLIMIT_SIGPENDING) ;Linux
(deflimit RLIMIT_STACK)
(deflimit RLIMIT_VMEM)

;;

(define *getlimit
  (foreign-lambda* bool ((long limit) (bool hard) ((c-pointer long) result)) "
    struct rlimit limits;
    rlim_t r;

    getrlimit(limit, &limits);

    if(hard) r = limits.rlim_max;
    else r = limits.rlim_cur;

    if(r == RLIM_INFINITY) return( 0 );

    *result = r;
    return( 1 );"))

(define (getlimit limit hard?)
  (let-location ((result long 0))
    (let ((success? (*getlimit limit hard? #$result)))
      (values success? result) ) ) )

(define setlimit
  (foreign-lambda* bool ((long limit) (bool hard) (long value) (bool inf)) "
    struct rlimit limits;

    getrlimit(limit, &limits);

    if(hard) limits.rlim_max = inf ? RLIM_INFINITY : (rlim_t)value;
    else limits.rlim_cur = inf ? RLIM_INFINITY : (rlim_t)value;

    return( setrlimit(limit, &limits) == 0 );"))

(define-foreign-variable strerror c-string "strerror(errno)")

;;

(define (check-limit loc lim)
  ;FIXME check rlimit const id real range; 0..255
  (unless (and (fixnum? lim) (fx< -1 lim) (fx< lim 256))
    (error loc "unsupported limit" lim) )
  lim )

(define (*setlimit limit hard? val)
  (let ((inf? (eqv? +inf.0 val)))
    (setlimit limit hard? (if inf? 0 (or val 0)) inf?) ) )

(define (**setlimit limit hard-or-val val)
  (if val
      (*setlimit limit hard-or-val val)
      (*setlimit limit #f hard-or-val) ) )

;;

(define rlimit
  (getter-with-setter
    (lambda (limit #!optional hard?)
      (let-values (((r v) (getlimit (check-limit 'rlimit limit) hard?)))
        (if r v +inf.0) ) )
    (lambda (limit #!optional hard?-or-val val)
      (unless (**setlimit (check-limit 'rlimit-setter limit) hard?-or-val val)
        (error 'rlimit-setter "unable to set resource limit" limit strerror) ) ) ) )

) ;module rlimit
