/* PR middle-end/128459 */
/* { dg-do compile { target int128 } } */
/* { dg-options "-O2 -fdump-tree-gimple" } */
/* If we are only interested in least significant 32 bits of
   __builtin_bitexpandg, we can cast both arguments to unsigned type
   with that precision, as no other bits participate in the result.  */
/* { dg-final { scan-tree-dump " = \\\(unsigned int\\\) x;" "gimple" } } */
/* { dg-final { scan-tree-dump " = \\\(unsigned int\\\) y;" "gimple" } } */

unsigned
foo (unsigned __int128 x, unsigned __int128 y)
{
  return __builtin_bitexpandg (x, y);
}
