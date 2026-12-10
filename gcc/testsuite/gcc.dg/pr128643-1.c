/* PR middle-end/128643 */
/* { dg-do compile { target { int128 && inff } } } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

int foo(unsigned __int128 x)
{
  return __builtin_isfinite((float)x);
}

/* { dg-final { scan-tree-dump-not "return 1" "optimized" } } */
