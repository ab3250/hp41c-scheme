;;(load "../uri-generic.scm")
(import uri-generic (chicken format) (chicken string) srfi-1 test)

(test-begin "uri-generic")

(define  path-cases
  '(;; test cases from Python URI implementation
    ("foo:xyz" "bar:abc" "bar:abc")
    ("http://example/x/y/z" "http://example/x/abc" "../abc")
    ("http://example2/x/y/z" "http://example/x/abc" "//example/x/abc")
    ("http://ex/x/y/z" "http://ex/x/r" "../r")

    ("http://ex/x/y"  "http://ex/x/q/r" "q/r")
    ("http://ex/x/y"  "http://ex/x/q/r#s" "q/r#s")
    ("http://ex/x/y"  "http://ex/x/q/r#s/t" "q/r#s/t")
    ("http://ex/x/y"  "ftp://ex/x/q/r" "ftp://ex/x/q/r")
    ("http://ex/x/y"  "http://ex/x/y"   "y")
    ("http://ex/x/y/" "http://ex/x/y/"  ".")
    ("http://ex/x/y/pdq" "http://ex/x/y/pdq" "pdq")
    ("http://ex/x/y/" "http://ex/x/y/z/" "z/")
    ("file:/swap/test/animal.rdf" "file:/swap/test/animal.rdf#Animal" "animal.rdf#Animal")
    ("file:/e/x/y/z" "file:/e/x/abc" "../abc")
    ("file:/example2/x/y/z" "file:/example/x/abc" "../../../example/x/abc")
    ("file:/ex/x/y/z" "file:/ex/x/r" "../r")
    ("file:/ex/x/y/z" "file:/r" "../../../r")
    ("file:/ex/x/y" "file:/ex/x/q/r" "q/r")
    ("file:/ex/x/y" "file:/ex/x/q/r#s" "q/r#s")
    ("file:/ex/x/y" "file:/ex/x/q/r#" "q/r#")
    ("file:/ex/x/y" "file:/ex/x/q/r#s/t" "q/r#s/t")
    ("file:/ex/x/y" "ftp://ex/x/q/r" "ftp://ex/x/q/r")
    ("file:/ex/x/y" "file:/ex/x/y" "y")
    ("file:/ex/x/y/" "file:/ex/x/y/" ".")
    ("file:/ex/x/y/pdq" "file:/ex/x/y/pdq" "pdq")
    ("file:/ex/x/y/" "file:/ex/x/y/z/" "z/")
    ("file:/devel/WWW/2000/10/swap/test/reluri-1.n3" "file://meetings.example.com/cal#m1" 
     "//meetings.example.com/cal#m1")
    ("file:/home/connolly/w3ccvs/WWW/2000/10/swap/test/reluri-1.n3" "file://meetings.example.com/cal#m1" 
     "//meetings.example.com/cal#m1")
    ("file:/some/dir/foo" "file:/some/dir/#blort" ".#blort")
    ("file:/some/dir/foo" "file:/some/dir/#" ".#")
    ;; From Graham Klyne Thu 20 Feb 2003 18:08:17 +0000
    ("http://example/x/y%2Fz"  "http://example/x/abc"     "abc")
    ("http://example/x/y/z"    "http://example/x%2Fabc"   "../../x%2Fabc")
    ("http://example/x/y%2Fz"  "http://example/x%2Fabc"   "../x%2Fabc")
    ("http://example/x%2Fy/z"  "http://example/x%2Fy/abc" "abc")
    ;; Ryan Lee
    ("http://example/x/abc.efg" "http://example/x/" ".")
    ))

(define base "http://a/b/c/d;p?q")

(define rfc-cases
  `(;; Examples from section 5.2.4
    ("/a/b/c/" "./../../g" "/a/g")
    ("/a/b/c/xyz" "./../../g" "/a/g") ; Input could've had a trailing component
    ("mid/content=5/" "../6" "mid/6")
    ("mid/content=5/7" "../6" "mid/6") ; Same here

    ;; "Normal examples", section 5.4.1
    (,base "g:h" "g:h")
    (,base "g" "http://a/b/c/g")
    (,base "./g" "http://a/b/c/g")
    (,base "g/" "http://a/b/c/g/")
    (,base "/g" "http://a/g")
    (,base "//g" "http://g")
    (,base "?y" "http://a/b/c/?y") 
    (,base "g?y" "http://a/b/c/g?y")
    (,base "#s" "http://a/b/c/d;p?q#s") 
    (,base "g#s" "http://a/b/c/g#s")
    (,base "g?y#s" "http://a/b/c/g?y#s")
    (,base ";x" "http://a/b/c/;x")
    (,base "g;x" "http://a/b/c/g;x")
    (,base "g;x?y#s" "http://a/b/c/g;x?y#s")
    (,base "."  "http://a/b/c/")
    (,base "./" "http://a/b/c/")
    (,base ".." "http://a/b/")
    (,base "../" "http://a/b/")
    (,base "../g" "http://a/b/g")
    (,base "../.." "http://a/")
    (,base "../../" "http://a/")
    (,base "../../g" "http://a/g")
    
    ;; "Abnormal examples", section 5.4.2
    (,base "" ,base)
    (,base "../../../g" "http://a/g") 
    (,base "../../../../g" "http://a/g")
    (,base "../../../.." "http://a/") ; Is this correct? Or http://a ?
    (,base "../../../../" "http://a/")
    (,base "/./g" "http://a/g")
    (,base "/../g" "http://a/g")
    (,base "g.." "http://a/b/c/g..")
    (,base "..g" "http://a/b/c/..g")
    
    (,base "./../g" "http://a/b/g")
    (,base "./g/." "http://a/b/c/g/") 
    (,base "g/./h" "http://a/b/c/g/h") 
    (,base "g/../h" "http://a/b/c/h")
    (,base "g;x=1/./y" "http://a/b/c/g;x=1/y") 
    (,base "g;x=1/../y" "http://a/b/c/y")  
    
    (,base "g?y/./x" "http://a/b/c/g?y/./x")
    (,base "g?y/../x" "http://a/b/c/g?y/../x")
    (,base "g#s/./x" "http://a/b/c/g#s/./x")
    (,base "g#s/../x" "http://a/b/c/g#s/../x")
    ))

(define extra-cases
  `(("?a=b&c=d" "" "?a=b&c=d")
    (,base "" "http://a/b/c/d;p?q")
    ("" ,base "http://a/b/c/d;p?q")
    (,base "http:" "http:")
    (,base "..%2f" "http://a/b/c/..%2f")
    ;; Assume an empty uri-reference is identical to "."
    ("http://a/b/c/d/" "" "http://a/b/c/d/")
    ("http://a/b/c/d" "" "http://a/b/c/d")
    ("http://a/b/c/d/" ".." "http://a/b/c/")
    ("http://a/b/c/d/" "../e" "http://a/b/c/e")
    ("http://a/b/c/d/" "../e/" "http://a/b/c/e/")
    ("http://a/b//c///d///" "../.." "http://a/b//c///d/")
    ("http://a/b/c/d/" "..//x" "http://a/b/c//x")
    ("http://a" "b" "http://a/b") ; RFC3986, section 5.2.3, first bullet point
    
    ;; Empty segments are segments nonetheless, so should be treated as such
    ;; [http://bugs.call-cc.org/ticket/396]
    ("http://a//b//c" "../../../.." "http://a/")
    ))

(define ipv6-host-literal-cases
  ;; From #1530, found by Vasilij Schneidermann
  `(("http://[::1]:8080" "::1")
    ;; From RFC 2732
    ("http://[FEDC:BA98:7654:3210:FEDC:BA98:7654:3210]:80/index.html" "FEDC:BA98:7654:3210:FEDC:BA98:7654:3210")
    ("http://[1080:0:0:0:8:800:200C:417A]/index.html" "1080:0:0:0:8:800:200C:417A")
    ("http://[3ffe:2a00:100:7031::1]" "3ffe:2a00:100:7031::1")
    ("http://[1080::8:800:200C:417A]/foo" "1080::8:800:200C:417A")
    ("http://[::192.9.5.5]/ipng" "::192.9.5.5")
    ("http://[::FFFF:129.144.52.38]:80/index.html" "::FFFF:129.144.52.38")
    ("http://[2010:836B:4179::836B:4179]" "2010:836B:4179::836B:4179")
    ;; ipv-future examples
    ("http://[vA.123456:789]/" "vA.123456:789")
    ;; Currently unsupported: ipv6 addresses are expected to always
    ;; have a colon in them.
    ;;("http://[vA.123456]/" "vA.123456")
    ))

(define reverse-extra-cases
  `((,base ,base "d;p")
    (,base "http://a/b/c/e" "e")
    (,base "http://a/b/c/" ".")
    (,base "http://a/b/e" "../e")
    (,base "http://a/b/c" "../c") ;; Slightly weird: dir in base, file in target
    (,base "http://a/b/" "..")
    (,base "http://a/" "../..") ;; or "/", but that's not convenient
    (,base "http://a" "//a") ; No relative representation possible
    (,base "http://b" "//b")
    (,base "http://b/" "//b/")
    (,base "http://b/c" "//b/c")
    (,base "ftp://a/b/c/d;p?q" "ftp://a/b/c/d;p?q")
    (,base "ftp://x/y/z;a?b" "ftp://x/y/z;a?b")
    ;; Found by Jim Ursetto.  This would become "", which is not
    ;; right when both are directories (see second case)
    ("/foo/bar" "/foo/bar" "bar")
    ("/foo/bar/" "/foo/bar/" ".")))

(test-group "uri test"
  (for-each (lambda (p)
              (let ((ubase (uri-reference (first p)))
                    (urabs  (uri-reference (second p)))
                    (uex   (uri-reference (third p))))
                (let* ((from (uri-relative-from urabs ubase))
                       (to    (uri-relative-to from ubase)))
                  (test (apply sprintf "~S * ~S -> ~S" p) uex from)
                  (test (apply sprintf "~S * ~S -> ~S" p) urabs to)
                  (unless (uri-fragment urabs)
                    (let ((uabs  (absolute-uri (second p))))
                      (test (sprintf "~S = ~S" uabs urabs) urabs uabs)))
                  ))
              (for-each
               (lambda (s)
                 (test (sprintf "~S = ~S" s (uri->string (uri-reference s)))
                       s (uri->string (uri-reference s))))
               p))
            path-cases))

(test-group "rfc test"
  (for-each (lambda (p)
              (let ((ubase (uri-reference (first p)))
                    (urabs  (uri-reference (second p)))
                    (uex   (uri-reference (third p))))
                (let* ((to    (uri-relative-to urabs ubase)))
                  (test (apply sprintf "~S * ~S -> ~S" p) uex to)
                  ))
              (for-each
               (lambda (s)
                 (test (sprintf "~S = ~S" s (uri->string (uri-reference s)))
                       s (uri->string (uri-reference s))))
               p))
            rfc-cases))

(test-group "extra-test"
  (for-each (lambda (p)
              (let ((ubase (uri-reference (first p)))
                    (urabs  (uri-reference (second p)))
                    (uex   (uri-reference (third p))))
                (let* ((to    (uri-relative-to urabs ubase)))
                  (test (apply sprintf "~S * ~S -> ~S" p) uex to)
                  )))
            extra-cases))

(test-group "ipv6 host literals"
  (for-each (lambda (p)
              (let ((uri (uri-reference (first p))))
                (test (apply sprintf "~S has host ~S" p)
                      (second p) (uri-host uri))
                (test-assert (sprintf "~S has an ipv6 host" (first p))
                             (uri-ipv6-host? uri))
                (test (sprintf "~S = ~S" (first p) (uri->string uri))
                      (uri->string uri) (first p))
                ))
            ipv6-host-literal-cases))

(test-group "reverse-extra-test"
  (for-each (lambda (p)
              (let ((ubase (uri-reference (first p)))
                    (urabs  (uri-reference (second p)))
                    (uex   (uri-reference (third p))))
                (let* ((to    (uri-relative-from urabs ubase)))
                  (test (apply sprintf "~S * ~S -> ~S" p) uex to)
                  )))
            reverse-extra-cases))

(define encode/decode-cases
  '(("foo?bar" "foo%3Fbar")
    ("foo&bar" "foo%26bar")
    ("foo%20bar" "foo%2520bar")
    ("foo\x00bar\n" "foo%00bar%0A")
    ;; UTF-8 breakage, reported by Adrien Ramos
    ("D&D - Création persos.html"
     "D%26D%20-%20Cr%C3%A9ation%20persos.html")))

(test-group "uri-encode-string test"
  (for-each (lambda (p)
              (let ((expected (second p))
                    (encoded (uri-encode-string (first p))))
                  (test (sprintf "~S -> ~S" (first p) expected) expected encoded)))
            encode/decode-cases))

(test-group "uri-decode-string test"
  (for-each (lambda (p)
              (let ((expected (first p))
                    (decoded (uri-decode-string (second p))))
                  (test (sprintf "~S -> ~S" (second p) expected) expected decoded)))
            encode/decode-cases))

(define normalize-case-cases
  '(("http://exa%2fmple/FOO%2fbar" "http://exa%2Fmple/FOO%2Fbar")
    ("http://EXA%2fMPLE/FOO%2fbar" "http://exa%2Fmple/FOO%2Fbar")
    ("HTTP://example/" "http://example/")
    ("/Example/" "/Example/")
    ("http://user:PASS@example/FOO%2fbar" "http://user:PASS@example/FOO%2Fbar")
    ("http://uS%2fer:PA%2fSS@example/FOO%2fbar" "http://uS%2Fer:PA%2FSS@example/FOO%2Fbar")
    ("HTTP://example/?mooH=MUMBLe%2f" "http://example/?mooH=MUMBLe%2F")
    ("http://example/#baR%2f" "http://example/#baR%2F")))

(test-group "normalize-case test"
  (for-each (lambda (p)
              (let ((case-normalized (uri-normalize-case (uri-reference (first p))))
                    (expected (second p)))
                  (test (sprintf "~S -> ~S" (first p) (second p)) expected (uri->string case-normalized (lambda (user pass) (conc user ":" pass))))))
            normalize-case-cases))

(define internal-representation-cases
  `(("scheme" ,uri-scheme
     ;; pct-encoding not allowed in scheme
     ("http.:" http.)
     ("http+:" http+)
     ("http-:" http-)
     ("HTTP:" HTTP)
     ("" #f)
     ("/foo" #f))
    ("host" ,uri-host
     ("//:123" "")
     ;; Thanks to Roel van der Hoorn for finding this one
     ("//%20/" "%20"))
    ("ipv6-host?" ,uri-ipv6-host?
     ("http://[::1]/bla" #t)
     ("http://127.0.0.1/bla" #f)
     ("http://localhost/1234" #f))
    ("ipv6-host?" ,uri-ipv6-host?
     ("http://[::1]/bla" #t)
     ("http://127.0.0.1/bla" #f)
     ("http://localhost/1234" #f))
    ("port" ,uri-port
     ("//host:123" 123))
    ("username" ,uri-username
     ("//foo" #f)
     ("//@" "")
     ("//foo@" "foo")
     ("//foo:bar@" "foo")
     ("//foo:bar:qux@" "foo")
     ("//foo%20bar@" "foo%20bar")
     ("//foo%3Abar:qux@" "foo%3Abar") ;; %3A = ':'
     ("//foo%2Ebar@" "foo.bar" "//foo.bar@"))
    ("password ",uri-password
     ("//foo" #f)
     ("//@" #f)
     ("//foo@" #f)
     ("//foo:bar@" "bar")
     ("//foo:bar:qux@" "bar:qux")
     ("//foo:bar%20qux@" "bar%20qux")
     ("//foo:bar%2Equx@" "bar.qux" "//foo:bar.qux@"))
    ("path" ,uri-path
     ("//foo" ())   ; Can path ever be #f?
     ("foo%20bar" ("foo%20bar"))
     ("foo%2Fbar" ("foo/bar"))
     ("foo%2ebar" ("foo.bar") "foo.bar")
     ("foo/bar%2Fqux" ("foo" "bar/qux"))
     ("foo/" ("foo" ""))
     
     ;; Empty path components preserved?  [http://bugs.call-cc.org/ticket/396]
     ("//foo//bar" (/ "" "bar"))
     ("//foo///bar" (/ "" "" "bar"))
     ("/foo//bar" (/ "foo" "" "bar"))
     ("/foo///bar" (/ "foo" "" "" "bar"))
     ("foo//bar" ("foo" "" "bar"))
     ("foo///bar" ("foo" "" "" "bar"))
     ("foo//" ("foo" "" ""))
     ("foo///" ("foo" "" "" ""))
     
     ("foo/bar:qux" ("foo" "bar:qux"))
     ("/foo%2Fbar" (/ "foo/bar"))
     ("/foo/" (/ "foo" ""))
     ("/" (/ ""))
     ("/?foo" (/ ""))
     ("/#foo" (/ ""))
     ("/foo:bar" (/ "foo:bar"))

     ;; UTF-8 breakage, reported by Adrien Ramos
     ("/D&D%20-%20Cr%C3%A9ation%20persos.html"
      (/ "D&D%20-%20Cr%C3%A9ation%20persos.html")))
    ("query ",uri-query
     ("//" #f)
     ("/?foo" "foo")
     ("?foo" "foo")
     ("?foo?bar" "foo?bar")
     ("?foo/bar" "foo/bar")
     ("?foo%3Fbar" "foo%3Fbar")
     ("?foo%2Ebar" "foo.bar" "?foo.bar"))
    ("fragment" ,uri-fragment
     ("?foo" #f)
     ("#bar" "bar")
     ("/#bar" "bar")
     ("?foo#bar" "bar")
     ("/?foo#bar" "bar")
     ("#foo?bar" "foo?bar")
     ("#foo/bar" "foo/bar")
     ("#foo%3Fbar" "foo%3Fbar")
     ("#foo%2Ebar" "foo.bar" "#foo.bar"))))

(test-group "internal representations"
  (for-each (lambda (p)
              (test-group (car p)
               (for-each (lambda (u)
                           (let ((in (first u))
                                 (internal (second u))
                                 (out (if (null? (cddr u))
                                          (first u)
                                          (third u)))
                                 (uri (uri-reference (first u))))
                             (test (sprintf "~S decoded as ~S" in internal)
                                   internal ((cadr p) uri))
                             (test (sprintf "~S encoded to ~S" internal out)
                                   out (uri->string uri
                                                    (lambda (u p)
                                                      (if p (conc u ":" p) u))))))
                         (cddr p))))
            internal-representation-cases))

;; I wonder if there's a term for this :)
(define non-relative-non-absolute-uri-references
  '("http://foo#frag"
    "http://foo?a=b#frag"
    "http://foo/bar#frag"
    "http://foo/bar?a=b#frag"))

(define absolute-uris
  '("http://foo"
    "http://foo?a=b"
    "http://foo/bar"
    "http://foo/bar?a=b"))

(define relative-refs
  `(""
    "bar"
    "bar?a=b"
    "bar#frag"
    "bar?a=b#frag"
    "/"
    "/bar"
    "/bar?a=b"
    "/bar#frag"
    "/bar?a=b#frag"
    "//foo"
    "//foo?a=b"
    "//foo#frag"
    "//foo?a=b#frag"
    "//foo/bar"
    "//foo/bar?a=b"
    "//foo/bar#frag"
    "//foo/bar?a=b#frag"))

(test-group "absolute/relative distinction"
  (for-each (lambda (s)
              (test-assert (sprintf "~S is a relative ref" s)
                           (relative-ref? (uri-reference s)))
              (test-assert (sprintf "~S is not an URI" s)
                           (not (uri? (uri-reference s))))
              (test-assert (sprintf "~S is not an absolute URI" s)
                           (not (absolute-uri? (uri-reference s))))
              (test-error (absolute-uri s)))
            relative-refs)
  (for-each (lambda (s)
              (test-assert (sprintf "~S is not a relative ref" s)
                           (not (relative-ref? (uri-reference s))))
              (test-assert (sprintf "~S is an URI" s)
                           (uri? (uri-reference s)))
              (test-assert (sprintf "~S is an absolute URI" s)
                           (absolute-uri? (uri-reference s)))
              (test (uri-reference s) (absolute-uri s)))
            absolute-uris)
  (for-each (lambda (s)
              (test-assert (sprintf "~S is not a relative ref" s)
                           (not (relative-ref? (uri-reference s))))
              (test-assert (sprintf "~S is an URI" s)
                           (uri? (uri-reference s)))
              (test-assert (sprintf "~S is not an absolute URI" s)
                           (not (absolute-uri? (uri-reference s))))
              ;; Should this give an error in the fragment case?
              (test-error (absolute-uri s)))
            non-relative-non-absolute-uri-references))

(define absolute-paths
  '("/"
    "/foo"
    "//foo/"
    "http://foo/bar"
    "http://foo/"
    "http://foo/#qux"
    "http://foo/?bar=qux"))

(define relative-paths
  '(""
    "http://foo"
    "//foo"
    "http://foo#bar"
    "http://foo?bar=qux"))

(test-group "absolute/relative path distinction"
  (for-each (lambda (s)
              (test-assert (sprintf "~S is not a relative path" s)
                           (not (uri-path-relative? (uri-reference s))))
              (test-assert (sprintf "~S is an absolute path" s)
                           (uri-path-absolute? (uri-reference s))))
            absolute-paths)
  (for-each (lambda (s)
              (test-assert (sprintf "~S is a relative path" s)
                           (uri-path-relative? (uri-reference s)))
              (test-assert (sprintf "~S is not an absolute path" s)
                           (not (uri-path-absolute? (uri-reference s)))))
            relative-paths))

;; Uri-references not allowed by the BNF
(define invalid-refs
  `(":" ;; This should be encoded to %3a, since an empty scheme is not allowed
    "1:" ;; scheme starts with ALPHA
    "//host:abc"  ;; port must be a number
    " " ;; make sure that any URIs with space < > " are rejected
    "foo " 
    " foo " 
    "<foo" 
    "foo>" 
    "<foo>" 
    "\"foo\"" 
    "%" ;; % must be followed by two hex digits
    "abc%xyz" 
    "http://foo.com/bar?a=b|c" ;; | must be encoded as %7C
    ))

(test-group "Invalid URI-references"
  (for-each (lambda (s)
              (test (sprintf "~S is not a valid uri-reference" s)
                    #f
                    (uri-reference s)))
            invalid-refs))

(test-group "miscellaneous"
  ;; Special case, see section 4.2
  (test "./foo:bar" (uri->string (update-uri (uri-reference "") path: '("foo:bar")))))


;; Examples URIs from RFC 4151 The 'tag' URI scheme 
;;
;; Tag URIs always contain a colon, so uri->string will prefix their
;; paths by ./ as per section 4.2 in RFC 3986
(define rfc4151-refs
  `(
    ("tag:timothy@hpl.hp.com,2001:web/externalHome"
     "tag:./timothy@hpl.hp.com,2001:web/externalHome")
    ("tag:sandro@w3.org,2004-05:Sandro"
     "tag:./sandro@w3.org,2004-05:Sandro"
     )
    ("tag:my-ids.com,2001-09-15:TimKindberg:presentations:UBath2004-05-19"
     "tag:./my-ids.com,2001-09-15:TimKindberg:presentations:UBath2004-05-19"
     )
    ("tag:blogger.com,1999:blog-555" 
     "tag:./blogger.com,1999:blog-555"
     )
    ("tag:yaml.org,2002:int" 
     "tag:./yaml.org,2002:int"
     )
    ))

(test-group "Example URIs from RFC 4151"
  (for-each (lambda (s) 
              (test (car s) (cadr s) (uri->string (uri-reference (car s)))))
            rfc4151-refs))

;; Examples URIs from RFC 4452 The 'info' URI scheme 
;;
(define rfc4452-refs
  `(
    ("info:ddc/22/eng//004.678"
     "info:ddc/22/eng//004.678")
    ("info:lccn/2002022641"
     "info:lccn/2002022641"
     )
    ("info:sici/0363-0277(19950315)120:5%3C%3E1.0.TX;2-V"
     "info:sici/0363-0277(19950315)120:5%3C%3E1.0.TX;2-V")
    ("info:bibcode/2003Icar..163..263Z"
     "info:bibcode/2003Icar..163..263Z")
    ))

(test-group "Example URIs from RFC 4452"
  (for-each (lambda (s) 
              (test (car s) (cadr s) (uri->string (uri-reference (car s)))))
            rfc4452-refs))

;; Examples URIs from RFC 5724 URI scheme for global system for mobile communication
;;
(define rfc5724-refs
  `(
    ("sms:+15105550101"
     "sms:+15105550101")
    ("sms:+15105550101,+15105550102"
     "sms:+15105550101,+15105550102")
    ("sms:+15105550101?body=hello%20there"
     "sms:+15105550101?body=hello%20there"
     )
    ))

(test-group "Example URIs from RFC 4452"
  (for-each (lambda (s) 
              (test (car s) (cadr s) (uri->string (uri-reference (car s)))))
            rfc5724-refs))


;; Examples URIs from RFC 4501 DNS URIs
;;
(define rfc4501-refs
  `(
    ("dns:www.example.org.?clAsS=IN;tYpE=A"
     "dns:www.example.org.?clAsS=IN;tYpE=A")
    ("dns://192.168.1.1/ftp.example.org?type=A"
     "dns://192.168.1.1/ftp.example.org?type=A")
    ("dns:world%20wide%20web.example%5c.domain.org?TYPE=TXT"
     "dns:world%20wide%20web.example%5c.domain.org?TYPE=TXT")
    ("dns://fw.example.org/*.%20%00.example?type=TXT"
     "dns://fw.example.org/*.%20%00.example?type=TXT")
    ))

(test-group "Example URIs from RFC 4501"
  (for-each (lambda (s) 
              (test (car s) (cadr s) (uri->string (uri-reference (car s)))))
            rfc4501-refs))

;; Examples URIs from RFC 5122
;;
(define rfc5122-refs
  `(("xmpp:nasty!%23$%25()*+,-.;=%3F%5B%5C%5D%5E_%60%7B%7C%7D~node@example.com"
     ("nasty!#$%()*+,-.;=?[\\]^_`{|}~node@example.com")) ;; the decoded path component
    ("xmpp:node@example.com/repulsive%20!%23%22$%25&'()*+,-.%2F:;%3C=%3E%3F%40%5B%5C%5D%5E_%60%7B%7C%7D~resource"
     ("node@example.com" "repulsive !#\"$%&'()*+,-./:;<=>?@[\\]^_`{|}~resource")) ;; the decoded path component
    ))
    

(test-group "Example URIs from RFC 5122"
  (for-each (lambda (s) 
              (test (car s) (cadr s) (map uri-decode-string (uri-path (uri-reference (car s))))))
            rfc5122-refs))

(define make-cases
  `(("http://example.com:123/foo/bar?a=b;c=d#location"
     scheme: http host: "example.com" port: 123 path: (/ "foo" "bar")
     query: "a=b;c=d" fragment: "location")
    ("//example.com:123/foo/bar?a=b;c=d#location"
     host: "example.com" port: 123 path: (/ "foo" "bar")
     query: "a=b;c=d" fragment: "location")
    ("/foo/bar?a=b;c=d#location"
     port: 123 path: (/ "foo" "bar") query: "a=b;c=d" fragment: "location")
    ("foo/bar?a=b;c=d#location"
     path: ("foo" "bar") query: "a=b;c=d" fragment: "location")
    ("/?a=b;c=d#location"
     path: (/ "") query: "a=b;c=d" fragment: "location")
    ("?a=b;c=d#location"
     query: "a=b;c=d" fragment: "location")
    ("#location"
     fragment: "location")
    ("//example.com?a=b;c=d"
     host: "example.com" query: "a=b;c=d")
    ("//example.com#location"
     host: "example.com" fragment: "location")
    ("/"
     path: (/ ""))
    ("/"
     path: (/))                         ; Not sure if this works by accident
    (""
     path: ())
    ("")))

(test-group "manual constructor"
  (for-each (lambda (u)
              (let* ((input (cdr u))
                     (oexp (first u))
                     (oact (apply make-uri input)))
                (test (sprintf "~S -> ~S" input oexp)
                      oexp (uri->string oact))))
            make-cases))

(test-end "uri-generic")

(unless (zero? (test-failure-count)) (exit 1))
