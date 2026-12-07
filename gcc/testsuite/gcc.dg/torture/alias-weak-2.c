/* Stores to a weak alias and to its target are not one access when
   another unit overrides the alias.  */
/* { dg-do run } */
/* { dg-require-alias "" } */
/* { dg-skip-if "BSS alias" { powerpc-ibm-aix* } } */
/* { dg-require-weak-override "" } */
/* { dg-additional-sources "alias-weak-2b.c" } */

struct S { long a, b; };

struct S xs = { 0, 0 };
extern struct S ys __attribute__((weak, alias ("xs")));
struct S *volatile sink;

__attribute__((noipa)) void
f (long *q)
{
  sink = &ys;
  xs.a = q[0];
  ys.b = q[1];
}

__attribute__((noipa)) void
g (long *__restrict q)
{
  sink = &ys;
  long u = q[0], v = q[1];
  xs.a = u;
  ys.b = v;
}

int
main (void)
{
  long q[2] = { 1, 2 };
  f (q);
  if (xs.a != 1 || xs.b != 0 || ys.a != 0 || ys.b != 2)
    __builtin_abort ();
  q[0] = 3;
  q[1] = 4;
  g (q);
  if (xs.a != 3 || xs.b != 0 || ys.a != 0 || ys.b != 4)
    __builtin_abort ();
  return 0;
}
