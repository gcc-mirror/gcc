/* PR ipa/109112 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */
/* { dg-require-effective-target strub } */
/* { dg-final { scan-tree-dump-not {[<>]=? 1[01]\)} "optimized" } } */

int __attribute__((strub)) var;

int
f (int x)
{
  __attribute__((assume (x >= 3 && x <= 5 && var != 7)));
  return x > 10 ? 1 : x == 3 ? 2 : 3;
}
