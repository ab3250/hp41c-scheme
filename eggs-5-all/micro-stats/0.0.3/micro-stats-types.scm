;;;;

(include "seq-utils-types")

(define-type real (or integer float ratnum))

(define-type statistics-alist (or null (list-of (pair symbol *))))

(define-type statistics-set-id (or symbol boolean))
