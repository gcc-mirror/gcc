/* PR rtl-optimization/128055 */
/* A store through a pointer to a weak alias does not kill a store to its
   target, or the other way round, when another unit overrides the alias.  */
/* { dg-do run } */
/* { dg-require-alias "" } */
/* { dg-skip-if "BSS alias" { powerpc-ibm-aix* } } */
/* { dg-require-weak-override "" } */
/* { dg-additional-sources "alias-weak-1b.c" } */

struct S { long a, b; };

long t1 = 0, t2 = 0, t4 = 0, t5 = 0, t6 = 0;
struct S t3 = { 0, 0 }, s0 = { 1, 2 }, s1 = { 3, 4 };
extern long w1 __attribute__((weak, alias ("t1")));
extern long w2 __attribute__((weak, alias ("t2")));
extern struct S w3 __attribute__((weak, alias ("t3")));
extern long w4 __attribute__((weak, alias ("t4")));
extern long u5 __attribute__((alias ("t5")));
extern long w5 __attribute__((weak, alias ("u5")));
extern long w6 __attribute__((weak, alias ("t6")));
long *volatile sink;

__attribute__((noipa)) long
f1 (int k)
{
  long *ptrs[2] = { &w1, &w1 };
  long *p = ptrs[k];
  t1 = 1;
  *p = 3;
  return t1;
}

__attribute__((noipa)) long
f2 (int k)
{
  long *ptrs[2] = { &t2, &t2 };
  long *p = ptrs[k];
  sink = &w2;
  w2 = 1;
  *p = 3;
  return w2;
}

__attribute__((noipa)) long
f3 (int k)
{
  struct S *ptrs[2] = { &w3, &w3 };
  struct S *p = ptrs[k];
  t3 = s0;
  *p = s1;
  return t3.a;
}

__attribute__((noipa)) long
f4 (int k)
{
  long *ptrs[2] = { &w4, &w4 };
  long *p = ptrs[k];
  t4 = 1;
  __builtin_memset (p, 0, sizeof (long));
  return t4;
}

__attribute__((noipa)) long
f5 (int k)
{
  long *ptrs[2] = { &w5, &w5 };
  long *p = ptrs[k];
  t5 = 1;
  *p = 3;
  return t5;
}

__attribute__((noipa)) void
f6 (int k)
{
  long *ptrs[2] = { &w6, &w6 };
  long *p = ptrs[k];
  *p = 3;
  t6 = 1;
}

int
main (void)
{
  if (f1 (0) != 1 || w1 != 3)
    __builtin_abort ();
  if (f2 (0) != 1 || t2 != 3)
    __builtin_abort ();
  if (f3 (0) != 1 || w3.a != 3)
    __builtin_abort ();
  if (f4 (0) != 1 || w4 != 0)
    __builtin_abort ();
  if (f5 (0) != 1 || w5 != 3)
    __builtin_abort ();
  f6 (0);
  if (w6 != 3 || t6 != 1)
    __builtin_abort ();
  return 0;
}
