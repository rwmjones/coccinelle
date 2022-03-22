@a@
identifier x;
@@

foo(x);

@script:python b@
x << a.x;
y;
z;
s;
c;
n;
e;
@@

print y
coccinelle.y = x
coccinelle.z = "something"
coccinelle.s = cocci.make_expr ("\"foo\"")
coccinelle.c = cocci.make_expr ("FOO")
coccinelle.n = cocci.make_expr ("42")
coccinelle.e = cocci.make_expr ("FOO + 42")
print y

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
