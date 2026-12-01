/* PR ipa/109112 */
/* { dg-do compile } */
/* { dg-options "-O2 -fstrub=all -fdump-tree-optimized" } */
/* { dg-require-effective-target strub } */
/* { dg-final { scan-tree-dump-not {[<>]=? 1[01]\)} "optimized" } } */

static inline int
h (int x)
{
  return x >= 3 && x <= 5;
}

int
f (int x)
{
  __attribute__((assume (h (x))));
  return x > 10 ? 1 : x == 3 ? 2 : 3;
}
