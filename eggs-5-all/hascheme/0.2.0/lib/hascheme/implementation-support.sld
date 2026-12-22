#| Slightly modified from:

Copyright (C) André van Tonder (2003). All Rights Reserved.

Permission is hereby granted, free of charge, to any person obtaining a
copy of this software and associated documentation files (the "Software"),
to deal in the Software without restriction, including without limitation
the rights to use, copy, modify, merge, publish, distribute, sublicense,
and/or sell copies of the Software, and to permit persons to whom the
Software is furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included
in all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR
OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE,
ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR
OTHER DEALINGS IN THE SOFTWARE.
|#

(define-library (hascheme implementation-support)
  (import (scheme base))
  (cond-expand
    ((or chicken gauche)
     (import (scheme lazy))
     (export delay force delay-force make-promise promise?))
    (else
     (export delay force delay-force make-promise promise?)
     (begin
       (define-record-type <promise>
         (%make-promise cmd)
         promise?
         (cmd promise-cmd set-promise-cmd!))
       (define (make-promise data)
         (if (promise? data)
             data
             (%make-promise (cmd #t data))))
       (define-record-type <cmd>
         (cmd eager? thunk)
         cmd?
         (eager? cmd-eager? set-cmd-eager!)
         (thunk cmd-thunk set-cmd-thunk!))
       (define-syntax delay
         (syntax-rules ()
           ((_ exp) (delay-force (%make-promise (cmd #t exp))))))
       (define-syntax delay-force
         (syntax-rules () ((_ exp) (%make-promise (cmd #f (lambda () exp))))))
       (define (force promise)
         ;; The main driving loop.
         ;; 
         ;; Forcing a non-promise just returns a promise.
         ;; Forcing a "delay" will run the thunk, store the returned value
         ;; in the promise, and return the value.
         ;; Forcing a "delay-force" will run the thunk, and then
         ;;  
         ;; 1. If the value is not a promise, store the retuend value and
         ;;    return the value.
         ;; 2. If the value is a promise, then the first promise becomes
         ;;    the returned promise. This is done by copying the state of
         ;;    the second promise into the first, and then *replacing* the
         ;;    mutatable state of the second promise with the first
         ;;    promise. The promise is then forced again, tail-recursively.
         (cond
           ((cmd? promise) (error 'force "internal error" promise))
           ((not (promise? promise)) promise)
           (else
            (let ((cmd (promise-cmd promise)))
              (if (cmd-eager? cmd)
                  (cmd-thunk cmd)
                  (let* ((promise* ((cmd-thunk cmd)))
                         (cmd (promise-cmd promise)))
                    (if (not (promise? promise*))
                        (begin
                          (set-cmd-eager! cmd #t)
                          (set-cmd-thunk! cmd promise*)
                          promise*)
                        (let* ((cmd* (promise-cmd promise*)))
                          (unless (cmd-eager? cmd)
                            (set-cmd-eager! cmd (cmd-eager? cmd*))
                            (set-cmd-thunk! cmd (cmd-thunk cmd*))
                            (set-promise-cmd! promise* cmd))
                          (force promise*)))))))))))))