(import mistie (chicken process-context))
(mistie-path (cons ".." (mistie-path)))
(mistie-load "basic.mistie")
(mistie-main "mistie.doc")
