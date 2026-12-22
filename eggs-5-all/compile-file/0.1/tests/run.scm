(import scheme compile-file)


(try-compile
	(string-append "#include <stdio.h>\n" 
		       "int main(int argc, char **argv) { printf(\"Hello, world!\\n\"); return 0; }\n")
        verbose: #t
        )

