(cond-expand
  (chicken-5
   (module (clojurian syntax) ()
"clojurian-syntax-impl"))
  (else
   (module clojurian-syntax ()
"clojurian-syntax-impl")))
