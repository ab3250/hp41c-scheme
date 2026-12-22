(import scheme (chicken base) (chicken port) test)
(test "sexp->C"
      #<<EOF
int main () {
    printf("cluck");
    return 0;
}

EOF
      (with-input-from-string "(fun int main () (printf \"cluck\") 0)"
	(lambda ()
	  (with-output-to-string (lambda () (include-relative "../sexpc.scm"))))))
