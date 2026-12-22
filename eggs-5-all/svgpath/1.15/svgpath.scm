(module svgpath
(path->string ->apath ->rpath ->mpath add-coords add-distances reverse-path measure-path)

(import
 scheme
 brev-separate
 (chicken base)
 (chicken string)
 (clojurian syntax)
 (rename match-generics (define-dx define))
 miscmacros
 srfi-1
 srfi-69
 strse
 sxpath)

(include "svgpath.brev"))
