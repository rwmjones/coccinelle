@a@
identifier x;
@@

foo(x);

@script:ocaml b@
x << a.x;
y;
z;
s;
c;
n;
e;
@@

y := make_ident x;
z := make_ident "something";
s := make_expr "\"foo\"";
c := make_expr "FOO";
n := make_expr "42";
e := make_expr "FOO + 42"

@c@
identifier b.y;
identifier b.z;
identifier a.x;
expression b.s;
expression b.c;
expression b.n;
expression b.e;
@@

- bar();
+ matched_bar(y,z,x, s, c, n, e);
