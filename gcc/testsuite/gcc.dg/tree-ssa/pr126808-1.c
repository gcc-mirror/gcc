/* PR tree-optimization/126808 */
/* { dg-do compile } */
/* { dg-options "-O1 -fdump-tree-optimized" } */

int
f_u32_to_u64 (unsigned int x)
{
  return __builtin_popcountll ((unsigned long long) (x & -x));
}

int
f_u16_to_u32 (unsigned short x)
{
  unsigned short t = x & -x;
  return __builtin_popcount (t);
}

int
f_u8_to_u32 (unsigned char x)
{
  unsigned char t = x & -x;
  return __builtin_popcount (t);
}

/* { dg-final { scan-tree-dump-not "popcount" "optimized" } } */
/* { dg-final { scan-tree-dump-not "\\.POPCOUNT" "optimized" } } */
