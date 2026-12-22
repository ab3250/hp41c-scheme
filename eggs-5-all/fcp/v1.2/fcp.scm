;; Copyright (C) 2022, Matt Welland
;;   All rights reserved.
;; 
;;   Redistribution and use in source and binary forms, with or without
;;   modification, are permitted provided that the following conditions are met:
;; 
;;   Redistributions of source code must retain the above copyright notice, this
;;   list of conditions and the following disclaimer.
;;   Redistributions in binary form must reproduce the above copyright notice,
;;   this list of conditions and the following disclaimer in the documentation
;;   and/or other materials provided with the distribution.
;;   Neither the name of the author nor the names of its contributors may be
;;   used to endorse or promote products derived from this software without
;;   specific prior written permission.
;; 
;;   THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
;;   AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;;   IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
;;   ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR CONTRIBUTORS BE
;;   LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
;;   CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
;;   SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
;;   INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
;;   CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
;;   ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
;;   POSSIBILITY OF SUCH DAMAGE.


(module fcp

(insert-file
 gen-ssk
 gen-usk
 retrieve-file
 register-directory
 verbosity
 host
 port

 ;; add lower level stuff later
 ;;
 ;; send-and-print
 ;; get-next-message
 ;; client-send-hello
 ;; wait-for-node-hello
 ;; test-dda
 ;; with-connection
 ;; make-key
 )

(import scheme
	(chicken io)
	(chicken tcp)
	(chicken base)
	(chicken file)
	(chicken string)
	(chicken port)
	(chicken pretty-print)
	(chicken process-context)
	(chicken process-context posix)
	(chicken time)
	(chicken condition)   ; Chicken 6 home of handle-exceptions; Chicken 5 provides it in (chicken base) too
	srfi-1
	srfi-18
	srfi-69
	base64
	regex
	matchable
	)
  
;; Portable multi-arity accessor standing in for make-parameter.
;;   (p)   -> current value      (used in fcp.scm: (host) (port))
;;   (p x) -> set to x, return x  (used in fcpapp.scm, freemail.scm, imap.scm)
;; make-parameter moved from (chicken base) to R7RS (scheme base) between
;; Chicken 5 and 6 and is not exported from (scheme base) in 5.4, so we
;; implement the same 0-arg-get / 1-arg-set contract here with only core
;; Scheme. parameterize is never called on these values anywhere in the
;; egg, so no dynamic-wind / continuation capture is required either.
(define (parameter-accessor value)
  (let ((v (list value)))
    (lambda args
      (if (null? args) (car v) (begin (set-car! v (car args)) (car args))))))

(define port    (parameter-accessor 9481))
(define host    (parameter-accessor "localhost")) ;; 127.0.0.1"))
(define verbosity (parameter-accessor 0))
(define debug-fake-hyphanet-path (parameter-accessor #f))

;; 2 - debug
;; 1 - normal
;; 0 - quiet, errors only
;;
(define (doprint v . params)
  (if (>= (verbosity) v)
      (with-output-to-port (current-error-port)
	(lambda ()(apply print params)))))

;; send conc of str with \r\n
;;
(define (send-and-print p . str)
  (let* ((basestr (apply conc str))
	 (fullstr (conc basestr "\r\n")))
    (display fullstr p)
    (flush-output p) ;; flush so the node sees each line promptly
    (doprint 2 "Sending: \""basestr"\"")))

(define *vars* (make-hash-table))
(define (save-vars dats)
  (map (lambda (dat)
	 (hash-table-set! *vars* (car dat)(cdr dat)))
       dats))

;; wait until val (a regex) matches an item in the input queue
;; then clear the queue
;;
(define (input-wait i val)
  (doprint 2 "Waiting for: "val)
  (let loop ()
    (let ((inl (read-line i)))
      (if (string-match val inl)
	  (doprint 2 "Got: "inl)
	  (begin
	    (doprint 2 "Received: "inl)
	    (loop))
	  ))))

(define (addr->baseaddress addr)
  (match (string-match "^(\\S+)\\s+(\\S+)\\s+<(.*)>$" addr)
    ((_ firstname lastname baseaddress)
     baseaddress)
    (else
     addr)))

;; get the next message and return an alist of vars
;; with _msgtype_ set to the message type
;;
(define (get-next-message i)
  (let loop ((res    '())
	     (msgtype #f))
    (let* ((inl (read-line i)))
      (doprint 2 "Recv: "inl)
      (if (not (eof-object? inl))
	  (if (not msgtype) ;; first line must be the type
	      (if (string-match ".*=.*" inl) ;; should never have an = in a message type
		  (begin
		    (doprint 0 "ERROR: expecting message type but got \""inl"\"")
		    (loop res msgtype))
		  (loop (cons `(_msgtype_ . ,inl) res) inl))
	      (match (string-match "^([^=]+)=(.*)$" inl)
		((_ var val)(loop (cons `(,(string->symbol var) . ,val) res) msgtype))
		(else
		 (if (equal? inl "EndMessage")
		     res
		     (begin
		       (doprint 0 "ERROR: expecting either var=val or EndMessage but got \""inl"\"")
		       (loop res msgtype))))))
	  res))))


(define (send-var o var val)
  (send-and-print o (conc var"="val)))

;; Hello

(define (client-send-hello o idstr)
  (send-and-print o "ClientHello")
  (send-var o "Name" idstr)
  (send-var o "ExpectedVersion" "2.0")
  (send-and-print o "EndMessage"))

(define (wait-for-node-hello i)
  (let* ((dat (get-next-message i))
	 (mtp (alist-ref '_msgtype_ dat)))
    (if (equal? mtp "NodeHello")
	(begin
	  (save-vars dat)
	  #t)
	(begin
	  (doprint 0 "ERROR: Expected NodeHello message but got "mtp)
	  #f))))

(define (send-watch-global o)
  (send-and-print o "WatchGlobal")
  (send-var o "Enabled" "true")
  (send-var o "VerbosityMask" "1")
  (send-and-print o "EndMessage"))

(define (test-dda i o directory)
  (let ((dir (or directory (current-directory))))
    (send-and-print o "TestDDARequest")
    (send-var o "Directory" dir)
    (send-var o "WantReadDirectory" "true")
    (send-var o "WantWriteDirectory" "true")
    (send-and-print o "EndMessage")
    (thread-sleep! 1) ;; is there a deterministic way?
    (let loop ()
      (if (char-ready? i)
	  (let* ((msg (get-next-message i)))
	    (cond
	     ((alist-ref 'ContentToWrite msg)
	      (let* ((content (alist-ref 'ContentToWrite msg))
		     (writefn (alist-ref 'WriteFilename msg))
		     (readfn  (alist-ref 'ReadFilename msg)))
		(if (not (and content writefn readfn))
		    (begin
		      (doprint 0 "Got " msg " but missing content, writefn or readfn.")
		      (loop))
		    (let* ((resdat (with-input-from-file readfn read-line)))
		      (with-output-to-file writefn
			(lambda () (print content)))
		      (send-and-print o "TestDDAResponse")
		      (send-var o "Directory" dir)
		      (send-var o "ReadContent" resdat)
		      (send-and-print o "EndMessage")
		      (loop)))))
	     ((equal? (alist-ref '_msgtype_ msg) "TestDDAComplete")
	      (doprint 2 "TestDDAComplete: " msg)
	      msg)
	     (else
	      (let ((desc (or (alist-ref 'ExtraDescription msg)
			      (alist-ref 'CodeDescription msg)
			      (alist-ref 'Description msg))))
		(if desc
		    (doprint 0 "ERROR in test-dda: " desc)
		    (doprint 0 "ERROR: in test-dda and got msg:\n" msg)))
	      (if (or (equal? (alist-ref 'ReadDirectoryAllowed msg) "false")
		      (equal? (alist-ref 'WriteDirectoryAllowed msg) "false")
		      (equal? (alist-ref '_msgtype_ msg) "ProtocolError")
		      (equal? (alist-ref '_msgtype_ msg) "SubLevelError")
		      (alist-ref 'ExtraDescription msg)
		      (alist-ref 'CodeDescription msg))
		  #f
		  (loop)))))
	  (begin ;; no input, sleep and peek again
	    (thread-sleep! 5)
	    (loop))))))

(define (with-connection key proc)
  (let-values (((i o)(tcp-connect (host) (port))))
    ;; idea was to do the hello here, however it didn't work.
    (dynamic-wind
	(lambda () (void))
	(lambda ()
	  (begin
	    (client-send-hello o key) ;; dunno why this didn't seem to work
	    (wait-for-node-hello i)   ;; same calls still needed when with-connection used
	    (proc i o)))
	(lambda ()
	  ;; dynamic-wind runs this cleanup exactly once; closing an
	  ;; already-closed (or EOF'd) port raises, which we swallow. Using
	  ;; handle-exceptions keeps this portable across Chicken 5 and 6
	  ;; (input/output-port-open? moved from (chicken base) to R7RS
	  ;; (scheme base) in 6.0, so we avoid depending on either home).
	  (handle-exceptions ex (void) (close-input-port i))
	  (handle-exceptions ex (void) (close-output-port o))))))

(define (retrieve-file uri directory fname #!key (timeout #f)) ;; timeout in seconds
  (let ((res (retrieve-file-core uri directory fname timeout)))
    (if (list? res) ;; something wrong but might be we can try again
	(let ((redir-uri (alist-ref 'RedirectURI res)))
	  (if redir-uri ;; it is a redirect, we can try again
	      (begin
		(doprint 0 "Retrying with "redir-uri)
		(retrieve-file redir-uri directory fname timeout: timeout))
	      (begin
		(doprint 0 "Unknown situation: \n"res)
		#f)))
	res)))

(define (retrieve-file-core uri directory fname timeout)
  (let* ((key (make-key (current-seconds) directory fname))
	 (fullname (conc directory"/"fname))
	 (start-time (current-seconds))
	 (timed-out? (lambda ()
		       (if timeout
			   (> (current-seconds)
			      (+ start-time timeout))
			   #f))))
    (with-connection
     key
     (lambda (i o)
       (if (not (test-dda i o directory))
	   #f
	   (begin
	     (send-and-print o "ClientGet")
	     (send-var o "IgnoreDS" "false")
	     (send-var o "DSOnly" "false")
       (send-var o "URI" uri)
       (send-var o "Identifier" key)
       (send-var o "Verbosity" "0")
       (send-var o "ReturnType" "disk")
       ;; (send-var o "MaxSize" "100")
       ;; (send-var o "MaxTempSize" "1000")
       (send-var o "MaxRetries" "100")
       (send-var o "PriorityClass" "1")
       (send-var o "Persistence" "connection")
       (send-var o "ClientToken" key)
       (send-var o "Global" "false")
       (send-var o "BinaryBlob" "false")
       ;; (send-var o "FilterData" "true")
       (send-var o "Filename" fullname)
       (send-and-print o "EndMessage")
       (let loop ()
	 (if (timed-out?)
	     #f
	     (let* ((msg (if (char-ready? i)
			     (get-next-message i)
			     #f))
		    (msgforus (and msg
				   (or (equal? (alist-ref 'Identifier msg) key)
				       (equal? (alist-ref 'ClientToken msg) key)
				       (equal? (alist-ref 'Filename msg) fullname)
				       ;; On connection-local requests without WatchGlobal,
				       ;; all progress/completion messages on this socket are ours
				       (member (alist-ref '_msgtype_ msg)
					       '("DataFound" "GetFailed" "ProtocolError"
						 "PersistentGet" "SimpleProgress"
						 "SendingToNetwork" "CompatibilityMode")))))
		    (msgtype  (and msg (alist-ref '_msgtype_ msg))))
	       (if msgforus
		   (cond
		    ((equal? msgtype "ProtocolError")
		     (doprint 0 "ERROR: "(or (alist-ref 'CodeDescription msg)
					     (conc "unknown error\nmessage="msg)))
		     #f) ;; stop, failed
		    ((member msgtype '("PersistentGet" "CompatibilityMode" "SendingToNetwork"));; these are ok, keep going
		     (loop))
		    ((alist-ref 'Succeeded msg) ;; Got data successfully
		     (let ((inline (alist-ref 'ContentToRead msg)))
		       (doprint 1 "Progress: "
		    "retrieved "(alist-ref 'Succeeded msg)
		    " out of "(alist-ref 'Required msg)
		    " and "(alist-ref 'Total msg))
		       (when inline
		         (doprint 1 "Wrote " (string-length inline)
		    " bytes from ContentToRead to " fullname)
		         (with-output-to-file fullname
		           (lambda () (display inline))))
		       (if (and (equal? (alist-ref 'FinalizedTotal msg) "true")
		    (file-exists? fullname))
		           #t ;; stop, succeeded
		           (if (and (equal? (alist-ref 'Min msg) "COMPAT_UNKNOWN")
		    (equal? (alist-ref 'Max msg) "COMPAT_UNKNOWN"))
		               (begin
		                (doprint 0 "Failed to find "uri)
		                #f) ;; stop, failed
		               (begin
		                (thread-sleep! 1)
		                (loop)))))) ;; keep going
		    ((member msgtype '("DataFound"))
		     (doprint 1 "Progress: "
			      "retrieved "(alist-ref 'DataLength msg)" Bytes")
		     (if (file-exists? fullname)
			 #t ;; stop, succeeded! Node wrote file via DDA
			 (if (and (equal? (alist-ref 'Min msg) "COMPAT_UNKNOWN")
				  (equal? (alist-ref 'Max msg) "COMPAT_UNKNOWN"))
			     (begin
			       (doprint 0 "Failed to find "uri)
			       #f) ;; stop, failed
			     (begin
			       (thread-sleep! 1)
			       (loop))))) ;; keep going
		    
		    ;; keep going
		    ;; ((Global . true) (Code . 27) (Fatal . true) (RedirectURI
		    ;; . USK@cTus3rIJDrXztHLaqINCqYdmYArbjgrZy5oxUQmE4UU,s4cfo-NuHLNlLCn55iqvHRW1INIX8obdWI17K91ml20,AQACAAE/fcp.scm/1/)
		    ;; (ShortCodeDescription . New URI) (CodeDescription . Permanent
		    ;; redirect: use the new URI) (Identifier
		    ;; . MTczNjkwNjkxNi0vdG1wL2RlbG1lLWZjcDMuc2Nt) (_msgtype_
		    ;; . GetFailed))

		    ((member msgtype '("GetFailed"))
		     (let* ((redir-uri (alist-ref 'RedirectURI msg)))
		       (if redir-uri
			   msg ;; return the message and return. 
			   (begin
			     (doprint 0 "Retrieve failed: \n"msg)
			     #f))))
		    (else
		     (doprint 0 "Unaccounted for message: \n"msg)
		     (loop)))
		   (begin
		     (thread-sleep! 1)
		     (loop))))
	     ))))))))

;; address format "First Last <first_last@something.freenet>"
;;
(define (insert-file directory fname #!optional (uri #f))
  (let ((key (make-key (current-seconds) directory fname)))
    (with-connection
     key
     (lambda (i o)
       ;; first send the DDA request
       (if (not (test-dda i o directory))
	   #f
	   (begin
	     (send-and-print o "ClientPut")
	     (send-var o "URI" (or uri "CHK@"))
	     (send-var o "UploadFrom" "disk")
	     (send-var o "Filename" (conc directory"/"fname))
	     (send-var o "Identifier" key)
	     ;; (send-var o "ClientToken" This is the debian sarge dvd number 1
	     (send-var o "Global" "true") ;; it'd be nice if send-var took #t and #f
	     (send-and-print o "EndMessage")
	     
	     (send-watch-global o)
	     (let loop ()
	       (if (char-ready? i)
		   (let* ((dats (get-next-message i))
			  (mtp  (alist-ref '_msgtype_ dats))
			  (msgforus (and dats
					 (equal? (alist-ref 'Identifier dats) key))))
		     ;; (doprint 2 "GOT: "dats)
		     (if msgforus
			 (cond
			  ((equal? mtp "URIGenerated")
			   (alist-ref 'URI dats))
			  ((or (equal? mtp "ProtocolError")
			       (equal? mtp "PutFailed"))
			   (let ((desc (or (alist-ref 'ExtraDescription dats)
					   (alist-ref 'CodeDescription dats)
					   (alist-ref 'Description dats))))
			     (if desc
				 (doprint 0 "ERROR inserting file: " desc)
				 (doprint 0 "ERROR inserting file: " dats)))
			   #f)
			  (else (loop)))
			 (loop)))
		   (begin
		     (display "." (current-error-port))
		     (flush-output (current-error-port))
		     (thread-sleep! 5)
		     (loop))))))))))

;; retrieve USK - need to handle this message:

;; CHK@
;; KSK@name
;; SSK@privateKey/docname-1
;; USK@privateKey/docname/0/

;; fname - name for the data
(define (ssk->usk insert-uri request-uri docname vernum)
  (let* ((baseuri-insert  (cadr (string-split insert-uri "@")))
	 (baseuri-request (cadr (string-split request-uri "@"))))
    `((InsertURI . ,(conc "USK@"baseuri-insert docname"/"vernum"/"))
      (RequestURI . ,(conc "USK@"baseuri-request docname"/"vernum)))))

(define (gen-usk docname vernum)
  (let* ((ssk (gen-ssk)))
    (ssk->usk (alist-ref 'InsertURI ssk)
	      (alist-ref 'RequestURI ssk)
	      docname
	      vernum)))

;; (insert-file "/home/matt" ".bashrc")
;; address format "First Last <first_last@something.freenet>"
;;
;; mode: 'ssk 'usk, anything else results in ssk
;;
(define (gen-ssk)
  (let* ((key (make-key (current-seconds) (current-process-id))))
    (with-connection
     key
     (lambda (i o)
       (send-and-print o "GenerateSSK")
       (send-var o "Identifier" key)
       (send-and-print o "EndMessage")
       ;; SSKKeypair
       ;; InsertURI=freenet:SSK@AKTTKG6YwjrHzWo67laRcoPqibyiTdyYufjVg54fBlWr,AwUSJG5ZS-FDZTqnt6skTzhxQe08T-fbKXj8aEHZsXM/
       ;; RequestURI=freenet:SSK@BnHXXv3Fa43w~~iz1tNUd~cj4OpUuDjVouOWZ5XlpX0,AwUSJG5ZS-FDZTqnt6skTzhxQe08T-fbKXj8aEHZsXM,AQABAAE/
       ;; Identifier=My Identifier from GenerateSSK
       ;; EndMessage
       (let loop ()
	 (let* ((msg (if (char-ready? i)
			 (get-next-message i)
			 #f)))
	   ;; (pp msg)
	   (if msg
	       (if (and (equal? (alist-ref '_msgtype_ msg) "SSKKeypair")
			(equal? (alist-ref 'Identifier msg) key))
		   msg
		   (begin
		     (thread-sleep! 1)
		     (loop)))
	       (begin
		 (thread-sleep! 1)
		 (loop)))))))))

(define (make-key . params)
  (let ((key (string-translate
	      (base64-encode (string-intersperse (map conc params) "-"))
	      "=" "x")))
    (doprint 2 "Created key "key)
    key))

(define (register-directory directory)
  ;; (let-values (((i o)(tcp-connect (host) (port))))
  ;;   (client-send-hello o key)
  ;;   (wait-for-node-hello i)
  (let ((key (make-key (current-seconds) directory)))
    (with-connection
     key
     (lambda (i o)
       ;; first send the DDA request
       (test-dda i o directory)))))

(define (fake-retrieve-file uri directory fname #!key (timeout #f))
  (create-directory (debug-fake-hyphanet-path) #t))

(define (fake-insert-file directory fname #!optional (uri #f))
  #f)

(define (fake-gen-ssk) #f)
(define (fake-gen-usk) #f)

(if (debug-fake-hyphanet-path)
    (begin
      (set! retrieve-file fake-retrieve-file)
      (set! insert-file   fake-insert-file)
      (set! gen-ssk       fake-gen-ssk)
      (set! gen-usk       fake-gen-usk)))

)
