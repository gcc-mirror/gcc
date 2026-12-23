/* PR tree-optimization/128166 */
/* { dg-do compile { target int128 } } */
/* { dg-options "-O2 -masm=att" } */

typedef unsigned long long u64;
typedef unsigned __int128 u128;

static inline __attribute__((always_inline)) u64
mulx_u64 (u64 a, u64 b, u64 *hi)
{
  u128 c = (u128) a * b;
  *hi = c >> 64;
  return c;
}

/* Only the low part of the first product and only the high part of
   the second product are used.  */

u64
f (u64 a, u64 b, u64 c)
{
  u64 t;
  u64 lo = mulx_u64 (a, b, &t);
  mulx_u64 (lo, c, &t);
  return t;
}

/* { dg-final { scan-assembler-times "\timulq\t" 1 } } */
/* { dg-final { scan-assembler-times "\tmul\[qx\]\t" 1 } } */
