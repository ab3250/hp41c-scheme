(import test)

(define-syntax xtest-assert
  (syntax-rules ()
    ((_ ?expected ?selector ?param ...)
     (test ?expected (?selector ?param ...)))))

(define cout void)                      ; Screw this
(define nl #f)

(import (rename sxml-modifications
             (sxml-delete modif:delete)
             (sxml-delete-undeep modif:delete-undeep)
             (sxml-insert-preceding modif:insert-preceding)
             (sxml-insert-following modif:insert-following)
             (sxml-insert-into modif:insert-into)
             (sxml-rename modif:rename)
             (sxml-modify sxml:modify)
             (sxml-modify! sxml:modify!)))

(test-group "sxml-modifications"
  (include "vmodif.scm"))
(test-exit)
