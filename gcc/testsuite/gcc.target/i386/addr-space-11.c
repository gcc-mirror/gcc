/* { dg-do compile { target bitint } } */
/* { dg-options "-O2 -fdump-tree-sra" } */

#if __BITINT_MAXWIDTH__ >= 192
typedef unsigned _BitInt(192) B;
struct A { int a[6]; };
struct R { B b; };
union X { struct A a; struct R r; };
extern __seg_fs struct A g;

void
foo (B *p)
{
  union X t;
  t.a = g;
  struct R r = t.r;
  *p = r.b + 1;
}
#endif

/* { dg-final { scan-tree-dump-not "MEM <<address-space-1>\[^\n\r]*&bitint" "sra" } } */
