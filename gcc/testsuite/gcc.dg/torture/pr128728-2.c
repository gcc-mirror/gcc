/* PR tree-optimization/128728 */
/* { dg-do run { target int128 } } */

/* A longhand high part over a 100-bit bit-field.  Where the 200-bit
   product cannot be expanded, it is lowered over halves of the 100-bit
   type, which does not fill its mode.  */

typedef unsigned __int128 u128;

struct S { u128 v : 100; };

#define M ((1ULL << 50) - 1)
#define XL (a.v & M)
#define XH (a.v >> 50)
#define YL (b.v & M)
#define YH (b.v >> 50)
#define ONES ((((u128) 1) << 100) - 1)

__attribute__((noipa)) u128
mulh (struct S a, struct S b)
{
  return XH * YH + ((XH * YL) >> 50) + ((XL * YH) >> 50)
	 + ((((XH * YL) & M) + ((XL * YH) & M) + ((XL * YL) >> 50)) >> 50);
}

int
main (void)
{
  struct S ones = { ONES }, half = { (u128) 1 << 50 };
  struct S x = { ((u128) 0x123456789ULL << 64) | 0xfedcba9876543210ULL };

  /* (2^100 - 1)^2 >> 100 is 2^100 - 2, 2^50 * 2^50 >> 100 is 1, and
     (2^100 - 1) * X >> 100 is X - 1 for 0 < X < 2^100.  */
  if (mulh (ones, ones) != ONES - 1
      || mulh (half, half) != 1
      || mulh (ones, x) != x.v - 1)
    __builtin_abort ();

  return 0;
}
