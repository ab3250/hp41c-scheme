;;;; string-interpolation-body.scm  -*- Scheme -*-
;;;; Kon Lovett, Jul '19
;;;; Kon Lovett, Jul '18
;;;; Kon Lovett, Sep '17

;; Issues
;;
;; - Uses ##sys#print-to-string

(define (string-interpolate/sanity str #!key (eval-tag #\#) (bracing? #f))
  ;
  ;FIXME #"Ṣọpẹ́" ;=> umm, no
  (define read-codepoint read-char)
  (define peek-codepoint peek-char)
  ;
  (let ((inp (open-input-string str)))
                  ;stack of objects (string components)
    (let advance ((objs '())
                  ;stack of chars (substring components)
                  (chrs #f) )
      ;
      ;"inject" char in front
      (define (push-char ch)
        `(,ch ,@(or chrs '())) )
      ;
      ;end of, possible, intermediate string
      (define (pop-string)
        (if (not chrs) objs
            `(,(reverse-list->string chrs) ,@objs) ) )
      ;
      ;"inject" object in front
      (define (push-object obj)
        `(,obj ,@(pop-string)) )
      ;
      ;in the body or not
      (let ((ch (read-codepoint inp)))
              ;we're done?
        (cond ((eof-object? ch)
            `(##sys#print-to-string (list ,@(reverse! (pop-string)))) )
              ;
              ;we're interpolating?
              ((char=? eval-tag ch)
                ;lookahead 1
                (let (
                  (ch (peek-codepoint inp)) )
                        ;trailing tag? then literal
                  (cond ((eof-object? ch)
                          (advance objs (push-char eval-tag)) )
                        ;
                        ;read tag : <tag><tag> -> <tag>
                        ((char=? eval-tag ch)
                          (advance objs (push-char (read-codepoint inp))) )
                        ;
                        ;WART read wrapped expression
                        ((and bracing? (char=? #\{ ch))
                          ;!!! we do not test for #\} !!!
                          (advance (push-object (car (read inp))) #f) )
                        ;
                        ;read expression
                        (else
                          (advance (push-object (read inp)) #f) ) ) ) )
              ;
              ;ordinary char!
              (else
                (advance objs (push-char ch)) ) ) ) ) ) )

(define (string-interpolate str #!key (eval-tag #\#))
  (parameterize ((parentheses-synonyms #t))
    (string-interpolate/sanity str #:eval-tag eval-tag #:bracing? #t) ) )
