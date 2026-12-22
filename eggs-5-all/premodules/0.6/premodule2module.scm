;; compile with csc
(import scheme premodules (only (chicken process-context) argv))
(premodule->module (cadr (argv)) (caddr (argv)))

