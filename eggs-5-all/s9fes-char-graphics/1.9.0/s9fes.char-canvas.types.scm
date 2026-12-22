
(define-type canvas (struct canvas))

(define-type plotter-configuration (list-of (or false char)))

(define-type plotter-config-arg (or char plotter-configuration))
