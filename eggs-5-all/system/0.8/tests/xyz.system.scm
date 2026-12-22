;;;; xyz.system.scm


(define-system xyz
  (file "z")
  (scheme-file "y" includes: '("z"))
  (compiled-scheme-file "x" depends: '("y")))
