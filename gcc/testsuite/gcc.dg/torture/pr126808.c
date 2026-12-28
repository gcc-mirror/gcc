/* PR tree-optimization/126808 */
/* { dg-do run } */
/* { dg-additional-options "-fwrapv" } */

__attribute__((noipa)) int
f_u32 (unsigned int x)
{
  return __builtin_popcountll ((unsigned long long) (x & -x));
}

__attribute__((noipa)) int
f_s32 (int x)
{
  return __builtin_popcountll ((unsigned long long) (x & -x));
}

int
main (void)
{
  unsigned int umax_bit = 1U << (sizeof (unsigned int) * __CHAR_BIT__ - 1);
  int smin = (int) umax_bit;
  int expected = (int) ((sizeof (unsigned long long) - sizeof (int))
			* __CHAR_BIT__ + 1);

  if (f_u32 (0) != 0 || f_u32 (1) != 1 || f_u32 (umax_bit) != 1
      || f_u32 (~0U) != 1)
    __builtin_abort ();

  if (f_s32 (0) != 0 || f_s32 (1) != 1 || f_s32 (-1) != 1
      || f_s32 (smin) != expected)
    __builtin_abort ();

  return 0;
}
