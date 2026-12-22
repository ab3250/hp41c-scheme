;;;; sparse-vectors-module.scm


(module sparse-vectors

	(make-sparse-vector
	 sparse-vector?
	 sparse-vector-ref
	 sparse-vector-set!
	 sparse-vector->list) 
		   
(import scheme 
        (chicken base)
        (chicken format)
        (chicken bitwise))

(include "sparse-vectors.scm")

)
