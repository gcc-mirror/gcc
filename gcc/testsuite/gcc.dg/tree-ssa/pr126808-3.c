/* PR tree-optimization/126808 */
/* Signed widening must not be folded because sign-extension of the
   minimum signed value sets additional high bits.  */
/* { dg-do compile } */
/* { dg-options "-O2 -fwrapv -fdump-tree-optimized" } */

int
f_s32_to_u64 (int x)
{
  return __builtin_popcountll ((unsigned long long) (x & -x));
}

/* { dg-final { scan-tree-dump "(?:__builtin_popcountll|\\.POPCOUNT)" "optimized" } } */
