;;;;

(include-relative "sequences-utils-types")

(define-type real (or integer float ratnum))  ;not complex

(define-type stats-alist (list-of (pair symbol *)))

(define-type stats-set-id (or symbol boolean))
