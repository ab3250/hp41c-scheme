(module geminih
(geminih)
(import
  (chicken base)
  (chicken syntax)
  scheme
  (clojurian syntax)
  anaphora
  strse
  (chicken string)
  (rename match-generics (define-dx define))
  brev-separate
  (chicken io)
  srfi-1)

(include "geminih.brev"))
