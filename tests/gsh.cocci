# spatch --ocaml-regexps

@@
identifier SFI =~ "\(sort\|SORT\)";
symbol P;
@@
+before();
SFI(P);
+after();
