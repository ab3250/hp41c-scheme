;; compile with csc
(import scheme premodules (only (chicken process-context) argv))
(premodule->docs (cadr (argv)) (caddr (argv)))

