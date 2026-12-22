(define-library (hascheme lists)
  (import (hascheme base) (hascheme case-lambda) (hascheme cxr) (hascheme eager))
  (export cons list xcons cons* make-list list-tabulate circular-list iota
          list-copy
          pair? null? proper-list? dotted-list? null-list? not-pair? list=
          car cdr
          cadr caar cddr cdar
          caaar caadr cadar caddr cdaar cdadr cddar cdddr
          caaaar caaadr caadar caaddr cadaar cadadr caddar cadddr
          cdaaar cdaadr cdadar cdaddr cddaar cddadr cdddar cddddr
          first second third fourth fifth sixth seventh eighth ninth tenth
          list-ref take drop take-right drop-right drop-right!
          split-at split-at! last last-pair
          length length>=? length>? length<? length<=? length=?
          append append! concatenate concatenate! reverse reverse!
          append-reverse append-reverse!
          zip unzip count
          fold fold! fold-right reduce reduce!
          unfold unfold-right append-map append-map! filter-map
          map map!
          filter remove partition
          filter! remove! partition!
          find find-tail take-while take-while! drop-while span break
          span! break!
          any every list-index member memv memq
          delete delete-duplicates
          delete! delete-duplicates!
          assoc assq assv alist-cons alist-copy alist-delete alist-delete!)
  (include "lists.scm"))