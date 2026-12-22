;;;; srfi-19-test.scm  -*- Scheme -*-

(import test)
(import (test-utils gloss) #;(only (chicken format) format))

;;;

(import (only (chicken platform) feature?))
(import (only (chicken time) current-seconds))
(import (only (srfi 1) delete-duplicates iota))  ;For current-date w/o tz-locale test
(import (only format format))                    ;For conversion test

(cond-expand
  (compiling
    (gloss)
    (gloss "***********************")
    (gloss "*  Expect Type Warnings")
    (gloss "***********************") )
  (else) )

(test-begin "SRFI 19")

;FIXME due to an empty "srfi-19.types" need both for actual scrutiny
(import srfi-19)                                 ;For feature test
(import srfi-19-timezone srfi-19-support
        srfi-19-date srfi-19-time
        srfi-19-io srfi-19-literals
        (srfi-19-date adjust)
        srfi-19-period)
;;;

;;

;FIXME need locale dependent tests

#| ;Unused
(import locale)
(define (with-locale lcl thunk)
  (let ((cur (current-locale)))
    (dynamic-wind
      (lambda () (current-locale lcl))
      thunk
      (lambda () (current-locale cur))) ) )
|#

;;

(test-group "Basics"
  (test-assert (feature? 'srfi-19))
)

(test-group "Original"
  (test-assert "Creating time (current-time time-tai)" (current-time time-tai))
  (test-assert "Creating time (current-time time-utc)" (current-time time-utc))
  (test-assert "Creating time (current-time time-monotonic)" (current-time time-monotonic))
  (test-assert "Creating time (current-time time-thread)" (current-time time-thread))
  (test-assert "Creating time (current-time time-process)" (current-time time-process))

  (test-assert "Testing time (time-resolution time-tai)" (time-resolution time-tai))
  (test-assert "Testing time (time-resolution time-utc)" (time-resolution time-utc))
  (test-assert "Testing time (time-resolution time-monotonic)" (time-resolution time-monotonic))
  (test-assert "Testing time (time-resolution time-thread)" (time-resolution time-thread))
  (test-assert "Testing time (time-resolution time-process)" (time-resolution time-process))

  (test-assert "Time nanos positive"
    (and-let* ((ct (current-time))
               ((time? ct)) )
      (not (negative? (time-nanosecond ct)))))

  (let ((t1 (make-time time-utc 0 1))
        (t2 (make-time time-utc 0 1))
        (t3 (make-time time-utc 0 2))
        (t11 (make-time time-utc 1001 1))
        (t12 (make-time time-utc 1001 1))
        (t13 (make-time time-utc 1001 2)) )
    (test-assert "Time comparison (time=? t1 t2)" (time=? t1 t2))
    (test-assert "Time comparison (time>? t3 t2)" (time>? t3 t2))
    (test-assert "Time comparison (time<? t2 t3)" (time<? t2 t3))
    (test-assert "Time comparison (time>=? t1 t2)" (time>=? t1 t2))
    (test-assert "Time comparison (time>=? t3 t2)" (time>=? t3 t2))
    (test-assert "Time comparison (time<=? t1 t2)" (time<=? t1 t2))
    (test-assert "Time comparison (time<=? t2 t3)" (time<=? t2 t3))
    (test-assert "Time comparison (time=? t11 t12)" (time=? t11 t12))
    (test-assert "Time comparison (time>? t13 t12)" (time>? t13 t12))
    (test-assert "Time comparison (time<? t12 t13)" (time<? t12 t13))
    (test-assert "Time comparison (time>=? t11 t12)" (time>=? t11 t12))
    (test-assert "Time comparison (time>=? t13 t12)" (time>=? t13 t12))
    (test-assert "Time comparison (time<=? t11 t12)" (time<=? t11 t12))
    (test-assert "Time comparison (time<=? t12 t13)" (time<=? t12 t13)) )

  (let ((t1 (make-time time-utc 0 3000))
        (t2 (make-time time-utc 0 1000))
        (t3 (make-time time-duration 0 2000))
        (t4 (make-time time-duration 0 -2000)) )
    (test-assert "Time difference 1" (time=? t3 (time-difference t1 t2)))
    (test-assert "Time difference 2" (time=? t4 (time-difference t2 t1))) )

  (define test-one-utc-tai-edge
    (let ((+cnt+ 0))
      (define (idmsg)
        (set! +cnt+ (add1 +cnt+))
        (string-append "TAI-UTC Conversions" " " (number->string +cnt+)) )
      (lambda (utc tai-diff tai-last-diff)
        (let* (;; right on the edge they should be the same
               (utc-basic (make-time time-utc 0 utc))
               (tai-basic (make-time time-tai 0 (+ utc tai-diff)))
               (utc->tai-basic (time-utc->time-tai utc-basic))
               (tai->utc-basic (time-tai->time-utc tai-basic))
               ;; a second before they should be the old diff
               (utc-basic-1 (make-time time-utc 0 (- utc 1)))
               (tai-basic-1 (make-time time-tai 0 (- (+ utc tai-last-diff) 1)))
               (utc->tai-basic-1 (time-utc->time-tai utc-basic-1))
               (tai->utc-basic-1 (time-tai->time-utc tai-basic-1))
               ;; a second later they should be the new diff
               (utc-basic+1 (make-time time-utc 0 (+ utc 1)))
               (tai-basic+1 (make-time time-tai 0 (+ (+ utc tai-diff) 1)))
               (utc->tai-basic+1 (time-utc->time-tai utc-basic+1))
               (tai->utc-basic+1 (time-tai->time-utc tai-basic+1))
               ;; ok, let's move the clock half a month or so plus half a second
               (shy (* 15 24 60 60))
               (hs (/ (expt 10 9) 2))
               ;; a second later they should be the new diff
               (utc-basic+2 (make-time time-utc hs (+ utc shy)))
               (tai-basic+2 (make-time time-tai hs (+ (+ utc tai-diff) shy)))
               (utc->tai-basic+2 (time-utc->time-tai utc-basic+2))
               (tai->utc-basic+2 (time-tai->time-utc tai-basic+2)) )
          (test-assert (idmsg) (time=? utc-basic tai->utc-basic))
          (test-assert (idmsg) (time=? tai-basic utc->tai-basic))
          (test-assert (idmsg) (time=? utc-basic-1 tai->utc-basic-1))
          (test-assert (idmsg) (time=? tai-basic-1 utc->tai-basic-1))
          (test-assert (idmsg) (time=? utc-basic+1 tai->utc-basic+1))
          (test-assert (idmsg) (time=? tai-basic+1 utc->tai-basic+1))
          (test-assert (idmsg) (time=? utc-basic+2 tai->utc-basic+2))
          (test-assert (idmsg) (time=? tai-basic+2 utc->tai-basic+2)) ) ) ) )

  (test-one-utc-tai-edge 915148800  32 31)
  (test-one-utc-tai-edge 867715200  31 30)
  (test-one-utc-tai-edge 820454400  30 29)
  (test-one-utc-tai-edge 773020800  29 28)
  (test-one-utc-tai-edge 741484800  28 27)
  (test-one-utc-tai-edge 709948800  27 26)
  (test-one-utc-tai-edge 662688000  26 25)
  (test-one-utc-tai-edge 631152000  25 24)
  (test-one-utc-tai-edge 567993600  24 23)
  (test-one-utc-tai-edge 489024000  23 22)
  (test-one-utc-tai-edge 425865600  22 21)
  (test-one-utc-tai-edge 394329600  21 20)
  (test-one-utc-tai-edge 362793600  20 19)
  (test-one-utc-tai-edge 315532800  19 18)
  (test-one-utc-tai-edge 283996800  18 17)
  (test-one-utc-tai-edge 252460800  17 16)
  (test-one-utc-tai-edge 220924800  16 15)
  (test-one-utc-tai-edge 189302400  15 14)
  (test-one-utc-tai-edge 157766400  14 13)
  (test-one-utc-tai-edge 126230400  13 12)
  (test-one-utc-tai-edge 94694400   12 11)
  (test-one-utc-tai-edge 78796800   11 10)
  (test-one-utc-tai-edge 63072000   10 0)
  (test-one-utc-tai-edge 0          0  0) ;; at the epoch
  (test-one-utc-tai-edge 10         0  0) ;; close to it ...
  (test-one-utc-tai-edge 1045789645 32 32) ;; about now ...

  (define (tm:date= d1 d2)
    (and (= (date-year d1) (date-year d2))
         (= (date-month d1) (date-month d2))
         (= (date-day d1) (date-day d2))
         (= (date-hour d1) (date-hour d2))
         (= (date-second d1) (date-second d2))
         (= (date-nanosecond d1) (date-nanosecond d2))
         (= (date-zone-offset d1) (date-zone-offset d2))))

  (define test-one-tai-date-edge
    (let ((+cnt+ 0))
      (define (idmsg)
        (set! +cnt+ (add1 +cnt+))
        (string-append "TAI-Date Conversions" " " (number->string +cnt+)) )
      (lambda (tai-diff dat)
        (let* ((tai (make-time time-tai 0 (+ 915148800 tai-diff)))
               (tai-dat (time-tai->date tai 0)) )
          ;(glossf "tai-dat: ~S | dat: ~S" (date->string tai-dat) (date->string dat))
          (test-assert (idmsg) (tm:date= tai-dat dat)) ) ) ) )

  (test-one-tai-date-edge 29 (make-date 0 58 59 23 31 12 1998 0))
  (test-one-tai-date-edge 30 (make-date 0 59 59 23 31 12 1998 0))
  (test-one-tai-date-edge 31 (make-date 0 60 59 23 31 12 1998 0))
  (test-one-tai-date-edge 32 (make-date 0 0 0 0 1 1 1999 0))

  (test-assert "Date-UTC Conversions"
    (and (time=?
           (make-time time-utc 0 (- 915148800 2))
           (date->time-utc (make-date 0 58 59 23 31 12 1998 0)))
         (time=?
           (make-time time-utc 0 (- 915148800 1))
           (date->time-utc (make-date 0 59 59 23 31 12 1998 0)))
         ;; yes, I think this is acutally right.
         (time=?
           (make-time time-utc 0 (- 915148800 0))
           (date->time-utc (make-date 0 60 59 23 31 12 1998 0)))
         (time=?
           (make-time time-utc 0 (- 915148800 0))
           (date->time-utc (make-date 0 0 0 0 1 1 1999 0)))
         (time=?
           (make-time time-utc 0 (+ 915148800 1))
           (date->time-utc (make-date 0 1 0 0 1 1 1999 0)))))

  (test-assert "TZ Offset conversions"
    (let ((ct-utc (make-time time-utc 6320000 1045944859))
          (ct-tai (make-time time-tai 6320000 1045944891))
          (cd (make-date 6320000 19 14 15 22 2 2003 -18000)) )
      (and (time=? ct-utc (date->time-utc cd))
           (time=? ct-tai (date->time-tai cd)))))

  ;srfi-19-test-suite.scm
  (let ((dates '((2020 12 31 . "53") ; Thursday, week 53
                 (2021 1 1   . "53") ; Friday, week 53 (previous year)
                 (2021 1 3   . "53") ; Sunday, week 53 (previous year)
                 (2021 1 4   . "01") ; Monday, week 1

                 (2019 12 29 . "52") ; Sunday, week 52
                 (2019 12 30 . "01") ; Monday, week 1 (next year)
                 (2019 12 31 . "01") ; Tuesday, week 1 (next year)
                 (2020 1 1   . "01") ; Wednesday, week 1

                 (2016 12 31 . "52") ; Saturday, week 52
                 (2017 1 1   . "52") ; Sunday, week 52 (previous year)
                 (2017 1 2   . "01") ; Monday, week 1
                 (2017 1 8   . "01") ; Sunday, week 1
                 (2017 1 9   . "02") ; Monday, week 2

                 (2014 12 28 . "52") ; Sunday, week 52
                 (2014 12 29 . "01") ; Monday, week 1 (next year)
                 (2014 12 30 . "01") ; Tuesday, week 1 (next year)
                 (2014 12 31 . "01") ; Wednesday, week 1 (next year)
                 (2015 1 1   . "01") ; Thursday, week 1
                 (2015 1 2   . "01") ; Friday, week 1
                 (2015 1 3   . "01") ; Saturday, week 1
                 (2015 1 4   . "01") ; Sunday, week 1
                 (2015 1 5   . "02") ; Monday, week 2
                 )))
    (for-each (lambda (date)
                (test (format #f "date->string ~~V ~S" date)
                      (cdddr date)
                      (date->string (make-date 0 0 0 0
                                               (caddr date) (cadr date) (car date)
                                               0)
                                    "~V")) )
            dates) )

  ;srfi-19-test-suite.scm
  (let ((d (make-date 0 1 2 3 4 5 2006 0)))
    (test " 3" (date->string d "~k"))
    (test " 3" (date->string d "~l"))
    (test "2006-05-04T03:02:01" (date->string d "~5"))
    (test "2006-05-04T03:02:01Z" (date->string d "~4"))
    (test "03:02:01" (date->string d "~3"))
    (test "03:02:01Z" (date->string d "~2")) )

  (test "date->string conversions"
        "~.Tue.Tuesday.Jun.June.Tue Jun 05 04:03:02-0200 2007.05.06/05/07. 5,02.000001,Jun.04"
        (date->string (make-date 1000 2 3 4 5 6 2007 -7200)
                      "~~.~a.~A.~b.~B.~c.~d.~D.~e,~f,~h.~H"))

  (test-assert "local-timezone-locale"
    (local-timezone-locale))

  (test "string->date conversions"
        (make-date 0 53 4 0 19 10 2006 (local-timezone-locale))
        (string->date "2006/10/19 00:04:53" "~Y/~m/~d ~H:~M:~S"))

  (test-assert "date<->julian-day conversions"
    (let ((test-date (make-date 0 0 0 0 1 1 2003 -7200)))
      (and (tm:date= test-date (julian-day->date (date->julian-day test-date) -7200))
           (= 365
              (- (date->julian-day (make-date 0 0 0 0 1 1 2004 0))
                 (date->julian-day (make-date 0 0 0 0 1 1 2003 0)))))))

  (test-assert "date->modified-julian-day conversions"
    (let ((test-date (make-date 0 0 0 0 1 1 2003 -7200)))
      (and (tm:date= test-date (modified-julian-day->date (date->modified-julian-day test-date) -7200))
           (= 365
              (- (date->modified-julian-day (make-date 0 0 0 0 1 1 2004 0))
                 (date->modified-julian-day (make-date 0 0 0 0 1 1 2003 0)))))))

  (test-assert "Time -> Date"
    (time->date (current-time)))

  (test "date-year-day [2.5 bad argument type for car]"
        1 (date-year-day (make-date 0 0 0 0 1 1 2007 0)))

  (test "~1 date->string [2.5 ISO-8601 conversion]"
        "2007-01-01"
        (date->string (string->date "2007-01-01" "~Y-~m-~d") "~1"))

  (test-assert "milliseconds->time [2.6.1 was using NS/S for conv!]"
    (let ((tim (milliseconds->time 10000)))
      (and (= 10 (time-second tim))
           (= 0 (time-nanosecond tim)))))

  (test-assert "Only one minute [2.6.1 current-date w/o tz-locale doing dst conv!]"
    (let* ((ls (foldl (lambda (acc n) (cons (date-minute (current-date)) acc))
                      '()
                      ;This number needs to be low enough that the fold completes
                      ;in sub-minute time (easy to achieve).
                      (iota 2000)))
           (ls (delete-duplicates ls)) )
      (= 1 (length ls))))

  (let ()

    (define (vector->date1 vec)
      (make-date
        0 0 0 0
        (vector-ref vec 2)
        (vector-ref vec 1)
        (vector-ref vec 0)
        0))

    (define (vector->date2 vec)
      (string->date
        (format "~4,48D~2,48D~2,48DZ" ; ZULU timezone!
                (vector-ref vec 0)
                (vector-ref vec 1)
                (vector-ref vec 2))
        "~Y~m~d~z"))

    (define (to-time obj ->date)
      (cond ((time? obj)   obj)
            ((date? obj)   (date->time-utc obj))
            ((vector? obj) (date->time-utc (->date obj)))))

    (define (distance-of-time ->date from to)
      (let* ((from-time (to-time from ->date))
             (to-time (to-time to ->date))
             (diff (time-difference from-time to-time))
             (distance-in-seconds (time-second diff)) )
        distance-in-seconds))

    (define vec1 (vector 2006 12 21))
    (define vec2 (vector 2006 12 19))
    (define vec3 (vector 2006 12 20))

    (define tod (current-date))

    (test-assert "Conversion"
      (let ((d1-1 (distance-of-time vector->date1 vec1 tod))
            (d1-2 (distance-of-time vector->date1 vec1 vec2))
            (d1-3 (distance-of-time vector->date1 vec3 tod))
            (d2-1 (distance-of-time vector->date2 vec1 tod))
            (d2-2 (distance-of-time vector->date2 vec1 vec2))
            (d2-3 (distance-of-time vector->date2 vec3 tod)) )
        (and (= d1-1 d2-1) (= d1-2 d2-2) (= d1-3 d2-3)))) )

  (test-assert "date-week-number"
    (and (eqv? 0 (date-week-number (make-date 0 0 0 0 1 1 2007 0) 0))
         (eqv? 51 (date-week-number (make-date 0 0 0 0 27 12 2006 0) 1))))

  (test-assert "date-week-day"
    (and (eqv? 1 (date-week-day (make-date 0 0 0 0 1 1 2007 0)))
         (eqv? 3 (date-week-day (make-date 0 0 0 0 27 12 2006 0)))))

  (test-assert "2010 leap seconds"
    (and (= 1230768032
            (time-second (date->time-tai (make-date 0 59 59 23 31 12 2008 0))))
         (= 1230768033
            (time-second (date->time-tai (make-date 0 60 59 23 31 12 2008 0))))
         (= 1230768034
            (time-second (date->time-tai (make-date 0 0 0 0 1 1 2009 0))))))

  (test-assert "1-1-0 not leap-day"
    (not (leap-day? (make-date 0 0 0 0 1 1 0 0))) )
  (test-assert "29-2-2024 leap-day"
    (leap-day? (make-date 0 0 0 0 29 2 2024 0)) )
)

;; Extensions

(test-begin "Extensions")

; invariants

(test-group "Year 0"
  (test-assert "seconds 0 <-> date"
    (zero? (date->seconds (seconds->date 0))))

  ;FIXME better year 0 tests
  (test-assert "make-date year 0"
    (zero? (date-year (make-date 0 0 0 0 1 1 0 0))) )
)

;Duplicate short & long month name keys (`may')
#; ;FIXME Needs method of swapping i18n bundles
(test-assert "Valid month of may"
  (with-locale "es_AR.utf8"
    (lambda ()
      (date=? (string->date "16 de Mayo de 2007" "~d de ~B de ~Y")
              (make-date 0 0 0 0 16 5 2007)))))

;at least one test, before use
(test 0 (time-compare (make-time 'duration 0 (* 3 7 24 60 60))
                      (make-time* #:weeks 3)))

(test-assert "Date Add Duration"
  (let ((dt (make-date 0 59 59 23 31 12 2008 0))
        (dr (make-time* #:days 3)) )
    (let ((tdt (date-add-duration dt dr)))
      (date=? tdt (make-date 0 59 59 23 3 1 2009 0)))))

(test-assert "Date Subtract Duration"
  (let ((dt (make-date 0 59 59 23 31 12 2008 0))
        (dr (make-time* #:days 3)) )
    (let ((tdt (date-subtract-duration dt dr)))
      (date=? tdt (make-date 0 59 59 23 28 12 2008 0)))))

(test-group "Date Adjust"

  (test-assert "date-adjust-last-day"
    (let ((jan31 (make-date 0 0 0 0 31 1 2010 3600))
          (feb28 (make-date 0 0 0 0 28 2 2010 3600)) )
      (date=? feb28 (date-adjust jan31 1 'months))))

  (test-assert "date-adjust-dst-dys-fixed"
    (let ((m (make-date 0 0 0 5 12 3 2011)))
      (= (date-hour m) (date-hour (date-adjust m 1 'days)))))

  (test-assert "date-adjust-dst-dys-day"
    (let ((m (make-date 0 0 0 5 12 3 2011)))
      (= (+ 1 (date-day m)) (date-day (date-adjust m 1 'days)))))

  (test-assert "date-adjust-dst-hrs-fixed"
    (let ((m (make-date 0 0 0 5 12 3 2011)))
      (= (date-hour m) (date-hour (date-adjust m 24 'hours)))))

  (test-assert "date-adjust-dst-hrs-day"
    (let ((m (make-date 0 0 0 5 12 3 2011)))
      (= (+ 1 (date-day m)) (date-day (date-adjust m 24 'hours)))))

  (test-assert "date-adjust*"
    (let ((jan31 (make-date 0 0 0 0 31 1 2012 3600))
          (mar01 (make-date 0 0 0 0 01 3 2012 3600)) )
      (date=? mar01 (date-adjust* jan31 #:dy 1 #:mon 1))))

  #; ;FIXME date-adjust needs to normalize date
  (test-assert "date-adjust w/ roll-over"
    (let ((jan31  (make-date 0         0 0 0 31 1 2012 3600))
          (feb01 (make-date 800000000 1 0 0 01 2 2012 3600)) )
      (date=? feb01 (date-adjust jan31 1.8 'sec))))

  (test-assert "date-adjust real days"
    (let ((jan31  (make-date 0 0 0 0 31 1 2012 3600))
          (jan31+ (make-date 0 0 12 19 1 2 2012 3600)) )
      (date=? jan31+ (date-adjust jan31 1.8 'days))))

  ;NOTE MomentJS says:
  ;
  ;If you are adding hours, minutes, seconds, or milliseconds, the
  ;assumption is that you want precision to the hour, and will result in a
  ;different hour.
  ;
  ;but if 1 day = 24 hours then the above is a problem.
  #;
  (test-assert "date-adjust-dst-hrs"
    (let ((m (make-date 0 0 0 5 12 3 2011)))
      (= (+ 1 (date-hour m)) (date-hour (date-adjust m 24 'hours)))))
)

;

(test-group "Time -> Real"
  (test-assert "real nanoseconds"
    (let ((tim (current-time)))
      ;(gloss (time->nanoseconds tim) (time->real tim #:nanoseconds))
      (= (time->nanoseconds tim) (time->real tim #:nanoseconds))))
  (test-assert "real microseconds"
    (let ((tim (current-time)))
      ;(gloss (time->microseconds tim) (time->real tim #:microseconds))
      (= (time->microseconds tim) (time->real tim #:microseconds))))
  (test-assert "real milliseconds"
    (let ((tim (current-time)))
      ;(gloss (time->milliseconds tim) (time->real tim #:milliseconds))
      (= (time->milliseconds tim) (time->real tim #:milliseconds))))
  (test-assert "real seconds"
    (let ((tim (current-time)))
      ;(gloss (time->seconds tim) (time->real tim #:seconds))
      (= (time->seconds tim) (time->real tim #:seconds))))
)

(test "-TZ Format"
      "2020-03-16T18:28:16-0700"
      (date->string (make-date 0 16 28 18 16 3 2020 -25200)
                    "~Y-~m-~dT~H:~M:~S~z"))

(test "+TZ Format"
      "2020-03-16T18:28:16+0700"
      (date->string (make-date 0 16 28 18 16 3 2020 25200)
                    "~Y-~m-~dT~H:~M:~S~z"))

(test-assert "time-utc->date failed"
  (time-utc->date (date->time-utc (make-date 0 0 0 0 1 1 1970 0))))

(test-assert "time-hash positive for non-zero time"
  (let ((val (time-hash (current-time))))
    ;(gloss "hash = " val)
    (and (fixnum? val) (positive? val))))

#; ;w/ salt not so
(test-assert "time-hash zero for zero time"
  (let ((val (time-hash (zero-time time-utc))))
    ;(gloss "hash = " val)
    (and (fixnum? val) (zero? val))))

(test-assert "time-hash positive for negative time"
  (let ((val (time-hash (make-time time-utc 1 -1))))
    ;(gloss "hash = " val)
    (and (fixnum? val) (positive? val))))

;NOTE `date-hash' is `time-hash'!
(test-assert "date-hash"
  (let ((val (date-hash (current-date))))
    ;(gloss "hash = " val)
    (and (fixnum? val) (positive? val))))

;; Literals

(import (only (chicken port) with-input-from-string))
(import srfi-19-literals)

(test-assert "Read Date Literal"
  (equal?
    '(make-date 0 16 28 18 16 3 2020 -25200)
    (with-input-from-string "2020-03-16T18:28:16-0700" read-date-literal)))

(test-assert "Read (BCE) Date Literal"
  (equal?
    '(make-date 0 16 28 18 16 3 -2020 -25200)
    (with-input-from-string "-2020-03-16T18:28:16-0700" read-date-literal)))

;#; ;this is of dubious benefit
(test-assert "Read (+) Time Literal"
  (equal?
    '(make-time 'utc 200 100)
    (with-input-from-string "UTC+100.200" read-time-literal)))

;#; ;this is of dubious benefit
(test-assert "Read (-) Time Literal"
  (equal?
    '(make-time 'utc 200 -100)
    (with-input-from-string "UTC-100.200" read-time-literal)))

;; seconds, nanoseconds, milliseconds

;time->nanoseconds
;time->milliseconds
;time->seconds
(let ((t++ (make-time time-utc 999999999 1))
      (t+- (make-time time-utc 999999999 -1))
      (t-+ (make-time time-utc -999999999 1))
      (t-- (make-time time-utc -999999999 -1)) )

  (test-assert (= 1999999999 (time->nanoseconds t++)))
  (test-assert (= -1999999999 (time->nanoseconds t+-)))
  (test-assert (= 1 (time->nanoseconds t-+)))
  (test-assert (= -1 (time->nanoseconds t--)))

  (test-assert (= 1999999999/1000000 (time->milliseconds t++)))
  (test-assert (= -1999999999/1000000 (time->milliseconds t+-)))
  (test-assert (= 1/1000000 (time->milliseconds t-+)))
  (test-assert (= -1/1000000 (time->milliseconds t--)))

  (test-assert (= 1999999999/1000000000 (time->seconds t++)))
  (test-assert (= -1999999999/1000000000 (time->seconds t+-)))
  (test-assert (= 1/1000000000 (time->seconds t-+)))
  (test-assert (= -1/1000000000 (time->seconds t--)))
)

;
(test "string->date ~f extension"
  '(59 500000000 "2024-02-24T12:34:59.5Z")
  (let ((d (string->date "2024-02-24T12:34:59.5Z" "~Y-~m-~dT~H:~M:~f~z")))
    (list (date-second d) (date-nanosecond d) (date->string d "~Y-~m-~dT~H:~M:~f~z"))))

;Note w/o exactness 59.4 - (trunc 59.4) = 0.399999999999999
(test "string->date ~f extension exactness"
  '(59 400000000 "2024-02-24T12:34:59.4Z")
  (let ((d (string->date "2024-02-24T12:34:59.4Z" "~Y-~m-~dT~H:~M:~f~z")))
    (list (date-second d) (date-nanosecond d) (date->string d "~Y-~m-~dT~H:~M:~f~z"))))

;; bug; reported on #irc by gahr, Jan 26

(let* ((today (current-date))
       (yesterday (date-subtract-duration today (make-time* #:days 1))) )
  (test-assert "today > yesterday" (date>? today yesterday))
  (test-assert "yesterday < today" (date<? yesterday today)) )

;making sure

(let* ((today (current-date))
       (y1 (date-subtract-duration today (make-time* #:days 1)))
       (y2 (date-adjust* today #:days -1)) )
  (test-assert "diff subtract, same result" (date=? y1 y2)) )

(let* ((today (current-date))
       (yesterday (date-adjust* today #:days -1)) )
  (test-assert "today <= today" (date<=? today today))
  (test-assert "today >= today" (date>=? today today))
  (test-assert "today = today" (date=? today today)) )

;
(let* ((today (current-date))
       (1dy (make-time* #:days 1))
       (yesterday (date-subtract-duration today 1dy))
       (tomarrow (date-add-duration today 1dy)) )
  (test -1 (date-compare today tomarrow))
  (test 0 (date-compare today today))
  (test 1 (date-compare today yesterday)) )

;
(let* ((now (current-time))
       (1dy (make-time* #:days 1))
       (yesterday (subtract-duration now 1dy))
       (tomarrow (add-duration now 1dy)) )
  (test -1 (time-compare now tomarrow))
  (test 0 (time-compare now now))
  (test 1 (time-compare now yesterday)) )

;
(test 0 (time-compare (make-time 'duration 1000000000/2 1)
                      (seconds->time 1.5)))
;NOTE precision loss
(test 0 (time-compare (make-time 'duration 999999999 1)
                      (seconds->time 1.9999999995)))

; Chibi extensions

(test-group "Chibi extensions"
  (test-group "monotonic-time/utc-time/etc."
    (test-group "errors"
      (test-error (monotonic-time 'a))
      (test-error (utc-time 1.2 'a))
      (test-error (gc-time 3+3i))
      (test-error (process-time 1 1.200))
      (test-error (thread-time 1.2 1))
    )
    ;how to test the value?
    (test-group "none"
      (test-assert
        (and (time? (monotonic-time))
             (time? (utc-time))
             (time? (tai-time))
             (time? (gc-time))
             (time? (process-time))
             (time? (thread-time))))
    )
    (test-group "one"
      (test (seconds->time 1.1 time-monotonic) (monotonic-time 1.1))
      (test (seconds->time 1.1 time-utc) (utc-time 1.1))
      (test (seconds->time 1.1 time-tai) (tai-time 1.1))
      (test (seconds->time 1.1 time-gc) (gc-time 1.1))
      (test (seconds->time 1.1 time-process) (process-time 1.1))
      (test (seconds->time 1.1 time-thread) (thread-time 1.1))
    )
    (test-group "two"
      (test (make-time time-monotonic 100000000 1) (monotonic-time 100000000 1))
      (test (make-time time-utc 100000000 1) (utc-time 100000000 1))
      (test (make-time time-tai 100000000 1) (tai-time 100000000 1))
      (test (make-time time-gc 100000000 1) (gc-time 100000000 1))
      (test (make-time time-process 100000000 1) (process-time 100000000 1))
      (test (make-time time-thread 100000000 1) (thread-time 100000000 1))
    )
  )

  (test-group "date->string"
    (test "~g"
          "3" (date->string (make-date 1000 2 3 4 3 6 2007 -7200) "~g"))
    ;NOTE a "stronger" test is locale sensitive, so test whether it doesn't fail
    (test-assert "~u"
      (string? (date->string (make-date 1000 2 3 4 3 6 2007 -7200) "~u")))
  )
)

;; make-date*

(test-group "make-date*"
  (test-assert "w/ tzo"
    (date=? (make-date 1000 2 3 4 3 6 2007 -7200)
            (make-date* 2007 6 3 4 3 2 1000 -7200)))
  (test-assert "w/o nums"
    (date=? (make-date 0 0 0 0 3 6 2007)
            (make-date* 2007 6 3)))
  (test-assert "w/ optn nums but locale"
    (date=? (make-date 0 3 20 4 3 6 2007 (local-timezone-locale))
            (make-date* 2007 6 3 4 20 3 (local-timezone-locale))))
)

;

(test-end "Extensions")

;;

(test-begin "Bug Fix")

;BUG #121 (??? - bug tracker very flakey)
(test-group "BUG #121"
  (let ((dat (make-date 0 2 1 13 10 11 2009 0)))
    ;(gloss "dat" dat)
    (test "2009"
          (format-date #f "~Y" dat)) )
  (let ((dat (make-date 1000 2 3 4 5 6 2007 -7200)))
    ;(gloss "dat" dat)
    ;(what's the point of this???)
    (test "~|Tue|Tuesday|Jun|June|Tue Jun 05 04:03:02-0200 2007|05|06/05/07| 5,02.000001,Jun.04"
          (format-date #f "~~|~a|~A|~b|~B|~c|~d|~D|~e,~f,~h.~H" dat)) )
)

;BUG #966 didn't recognise
(test-assert "does recognise the first item in abbrev vectors for any lang"
  (and (date=? (scan-date "Mon, 12 Jan 2014 03:46:09 +0100" "~a, ~d ~b ~Y ~H:~M:~S ~z")
               (make-date 0 9 46 3 12 1 2014 3600))
       (date=? (scan-date "Sun, 12 Jan 2014 03:46:09 +0100" "~a, ~d ~b ~Y ~H:~M:~S ~z")
               (make-date 0 9 46 3 12 1 2014 3600))))

;BUG #1000
(test-assert "srfi-18-time-works"
  (let ((m (make-date 0 0 0 0 21 3 2013)))
    (let ((tim (date->time m)))
      (time=? tim
              (add-duration (zero-time 'utc)
                            (srfi-18-time->time (time->srfi-18-time tim)))))))

;BUG ??? failed due to TZC check but OptnTZI type
(test-assert "(seconds->date X 0) works"
  (seconds->date 0 0))

;reported by tokyo_jesus on #chicken irc
;failed due to flonum seconds->utc-time argument
(test-assert "(seconds->date 250.0) works"
  (and (seconds->date 250) (seconds->date 250.0)))

;BUG ??? failed how?
(test-assert "(current-date) works"
  (current-date))

;module startup cost makes for any difference?
;larger after a build (?)
(define-constant MAX-TIME-DRIFT 3)

(define-inline (time-drift crs ct)
  ;NOTE dropping subseconds since execution not isolated
  (- crs (floor (time->seconds ct))) )

(define-inline (current-time-drift)
  (time-drift (current-seconds) (current-time)) )

;FIXME system seconds doesn't always match our seconds
(test-group "Time drift"
  ;#;
  (let ((crs (current-seconds))
        (ct (current-time)) )
    (gloss "drift" (- crs (floor (time->seconds ct))) "=" crs "-" ct)
    (test-assert "some current seconds vs time drift"
      (<= (- MAX-TIME-DRIFT) (time-drift crs ct) MAX-TIME-DRIFT)) )
  #;
  (test-assert "no current seconds vs time drift"
    (zero? (current-time-drift)))
)

(test-group "partial date input"
  ;insufficient info
  (test-error (string->date "2026" "~Y"))
  (test-error (string->date "Sun" "~a"))
  ;exception, some time uses today default
  (test 5 (date-hour (string->date "05:10" "~H:~M")))
  (test 10 (date-minute (string->date "05:10" "~H:~M")))
)

;from nim time library docu(?)
(test-group "tzoff change"
  (test (make-duration seconds: 90000)
        (date-difference (make-date* 2018 03 26 12 00 00 00 3600)
                         (make-date* 2018 03 25 12 00 00 00 7200)))
  ;(test (make-duration seconds: 90000)
  ;      (date-difference #@2018-03-26T12:00:00+0100
  ;                       #@2018-03-25T12:00:00+0200))
)

;

(test-end "Bug Fix")

;; Time Period

(test-group "Time Period (Extension)"
  (import srfi-19-period)

  (let* ((dt (current-date))
         (tm (begin (gloss "Please wait 1 second...") (sleep 1) (current-time)))
         (tpdt (make-time-period dt dt))
         (tptm (make-time-period tm tm)) )
      (test-assert "same date time-period" (time-period? tpdt))
      (test-assert "same time time-period" (time-period? tptm))
      (test-assert "same date time-period null" (time-period-null? tpdt))
      (test-assert "same time time-period null" (time-period-null? tptm))
      ;(glossf "tp date: ~S" tpdt)
      ;(glossf "tp time: ~S" tptm)
      (test-assert "date precedes time" (time-period-precedes? tpdt tptm))
      (test-assert "time preceded-by date" (time-period-preceded-by? tptm tpdt))
      (test-assert "date <= time" (time-period<=? tpdt tptm))
      (test-assert "time >= date" (time-period>=? tptm tpdt))
      (test -1 (time-period-compare tpdt tptm))
      (test 0 (time-period-compare tptm tptm))
      (test 1 (time-period-compare tptm tpdt))
      (test-assert "time-period date precedes time" (time-period-preceding tpdt tptm))
      ;(glossf "tp preceding: ~S" (time-period-preceding tpdt tptm))
      (test-assert "time-period date not succeeds time" (not (time-period-succeeding tpdt tptm)))
      (test-assert "time-period time succeeds date" (time-period-succeeding tptm tpdt))
      ;(glossf "tp succeeding: ~S" (time-period-succeeding tptm tpdt))
      (test-assert "time-period copy" (time-period=? tpdt (time-period-copy tpdt)))
      ;(glossf "time-period copy: ~S" (time-period-copy tpdt))
      (test-assert (eq? time-utc (time-period-type tpdt)))
      (test 0 (time-compare (time-period-begin tpdt) (time-period-end tpdt)))
      (test "time-period last 1ns diff"
            1 (- (time->nanoseconds (time-period-end tpdt))
                 (time->nanoseconds (time-period-last tpdt))))
      ;(glossf "tp last: ~S" (time-period-last tpdt))
      (test-assert (time-zero? (time-period-duration tpdt)))
      ;(glossf "tp duration: ~S" (time-period-duration tpdt))
      ;NOTE `time-period-hash' is `time-hash'!
      (test-assert "time-period-hash"
        (let ((val (time-period-hash tpdt)))
          ;(gloss "hash = " val)
          (and (fixnum? val) (positive? val)))) )
)

;;FIXME TBD tests

; BUG - utc vs local in current-date
; Negative years
; Time w/ +/- nanos & +/- secs
; Duration
; Time Aritmetic (+ - * /)
; Date Comparision
; Date Aritmetic
; Period ctors, properties, relations, operations, clock-type alignment

;;;

(test-end "SRFI 19")

(test-exit)
