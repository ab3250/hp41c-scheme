(define-library (nitrate)
  (import (scheme base) (scheme case-lambda) (srfi 225))
  (export dto empty-dict
          define-recpat
          mt match match-rev match-pr
          b~ _~ matcher-wrapper
          if~ if*~ fail~ and~ or~ not~ opt~ as-many~
          ?~ inspect~ xfrm~
          =~ =Reps~ signmag~
          cons~ cons*~ list~ list-tail~ list-ref~ member-tail~ member~
          assoc~ every~ list*~
          vector~ vector-ref~)
  (include "nitrate.scm"))