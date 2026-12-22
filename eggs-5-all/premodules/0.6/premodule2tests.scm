;; compile with csc
(import scheme premodules (only (chicken process-context) argv))
(premodule->tests (cadr (argv)) (caddr (argv)))

