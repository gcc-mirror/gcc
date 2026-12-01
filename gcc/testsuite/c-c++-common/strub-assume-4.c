/* PR ipa/109112 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */
/* { dg-require-effective-target strub } */
/* { dg-final { scan-tree-dump-not {[<>]=? 1[01]\)} "optimized" } } */

static inline __attribute__((strub ("at-calls"))) int
h1 (int x)
{
  return x >= 3 && x <= 5;
}

static inline __attribute__((strub ("internal"))) int
h2 (int x)
{
  return x >= 3 && x <= 5;
}

int
f1 (int x)
{
  __attribute__((assume (h1 (x))));
  return x > 10 ? 1 : x == 3 ? 2 : 3;
}

int
f2 (int x)
{
  __attribute__((assume (h2 (x))));
  return x > 11 ? 1 : x == 3 ? 2 : 3;
}
