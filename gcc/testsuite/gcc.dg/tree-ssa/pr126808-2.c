/* PR tree-optimization/126808 */
/* { dg-do compile { target bitint } } */
/* { dg-options "-O2 -std=c23 -fdump-tree-optimized" } */

typedef unsigned _BitInt(37) u37;

int
f_u37 (u37 x)
{
  return __builtin_popcountg (x & -x);
}

int
f_u37_to_u64 (u37 x)
{
  return __builtin_popcountll ((unsigned long long) (x & -x));
}

#if __BITINT_MAXWIDTH__ >= 129
typedef unsigned _BitInt(129) u129;

int
f_u129 (u129 x)
{
  return __builtin_popcountg (x & -x);
}

int
f_u37_to_u129 (u37 x)
{
  return __builtin_popcountg ((u129) (x & -x));
}
#endif

/* { dg-final { scan-tree-dump-not "popcount" "optimized" } } */
/* { dg-final { scan-tree-dump-not "\\.POPCOUNT" "optimized" } } */
