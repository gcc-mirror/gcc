// PR tree-optimization/128465
// { dg-do compile }
// { dg-options "-O2 -Wuninitialized" }

struct E {};
struct S { char c; E d; S () : c(0), d() {} };
void foo (const E &);

void
bar ()
{
  S s;
  foo (s.d);	// { dg-bogus "'s' may be used uninitialized" }
}
