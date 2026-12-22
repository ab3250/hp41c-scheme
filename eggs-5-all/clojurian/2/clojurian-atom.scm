(cond-expand
  (chicken-5
   (module (clojurian atom) ()
     "clojurian-atom-impl"))
  (else
   (module clojurian-atom ()
     "clojurian-atom-impl")))
