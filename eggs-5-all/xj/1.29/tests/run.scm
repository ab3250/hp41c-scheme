(import scsh-process)
(unless (equal? "{\"ever\":\n  [\"and\"]}\n"
		(run/string (pipe (echo "<ever>and</ever>") (xj))))
  (error "xj not giving expected output."))
