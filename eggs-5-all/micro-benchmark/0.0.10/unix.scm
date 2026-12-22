(foreign-declare "#include <time.h>")

(define reliable-microsecs (foreign-lambda* double ()
  "struct timespec ts;
   // Assume CLOCK_MONOTONIC & no other possible errors
   clock_gettime( CLOCK_MONOTONIC, &ts );
   return( ((double) ts.tv_sec) * 1e6 + ((double) ts.tv_nsec) / 1e3 );"))
