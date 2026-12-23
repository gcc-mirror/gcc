/* PR tree-optimization/128166 */
/* { dg-do compile { target int128 } } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

typedef unsigned long long u64;
typedef unsigned __int128 u128;

static inline __attribute__((always_inline)) u64
mulx_u64 (u64 a, u64 b, u64 *hi)
{
  u128 c = (u128) a * b;
  *hi = c >> 64;
  return c;
}

/* Only the low part of the product is used.  */

u64
f1 (u64 a, u64 b)
{
  u64 t;
  return mulx_u64 (a, b, &t);
}

/* The low part of the first product is zero-extended again, which is
   canonicalized to a BIT_AND_EXPR of the wide product.  */

u64
f2 (u64 a, u64 b, u64 c)
{
  u64 t;
  u64 lo = mulx_u64 (a, b, &t);
  mulx_u64 (lo, c, &t);
  return t;
}

/* Both parts of the product are used, the wide multiplication stays.  */

u64
f3 (u64 a, u64 b, u64 *hi)
{
  return mulx_u64 (a, b, hi);
}

/* The low and the high part are computed by two helpers.  The products
   are shared after inlining, so the wide multiplication stays.  */

static inline __attribute__((always_inline)) u64
mul_lo (u64 a, u64 b)
{
  u128 c = (u128) a * b;
  return c;
}

static inline __attribute__((always_inline)) u64
mul_hi (u64 a, u64 b)
{
  u128 c = (u128) a * b;
  return c >> 64;
}

void
f4 (u64 a, u64 b, u64 *lo, u64 *hi)
{
  *lo = mul_lo (a, b);
  *hi = mul_hi (a, b);
}

/* { dg-final { scan-tree-dump-times "= \[ab\]_\[0-9\]+\\(D\\) \\* \[ab\]_\[0-9\]+\\(D\\);" 2 "optimized" } } */
