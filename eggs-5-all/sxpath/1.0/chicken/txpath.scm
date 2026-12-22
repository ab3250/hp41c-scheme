(module txpath
  (sxml:core-last
   sxml:core-position
   sxml:core-count
   sxml:core-id
   sxml:core-local-name
   sxml:core-namespace-uri
   sxml:core-name
   sxml:core-string
   sxml:core-concat
   sxml:core-starts-with
   sxml:core-contains
   sxml:core-substring-before
   sxml:core-substring-after
   sxml:core-substring
   sxml:core-string-length
   sxml:core-normalize-space
   sxml:core-translate
   sxml:core-boolean
   sxml:core-not
   sxml:core-true
   sxml:core-false
   sxml:core-lang
   sxml:core-number
   sxml:core-sum
   sxml:core-floor
   sxml:core-ceiling
   sxml:core-round
   sxml:classic-params
   sxml:xpath
   sxml:xpointer
   sxml:xpath-expr
   sxml:xpath+index
   sxml:xpath+root
   sxml:xpath+root+vars
   sxml:xpointer+index
   sxml:xpointer+root+vars
   txpath)

(import scheme (only (chicken base) include exit)
        sxpath-lolevel xpath-parser)

(include "chicken/common.scm")
(include "sxml-tools/txpath.scm")
)
