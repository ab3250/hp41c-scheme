(module dwim-sort
(sort sorta smallest biggest)
(import
 srfi-1
 srfi-69
 scheme
 (chicken base)
 (chicken syntax)
 brev-separate
 (rename match-generics (define-dx define)))

(include "dwim-sort.brev"))
