/* { dg-do compile } */
/* { dg-options "-O2 -march=rv64gcv -mabi=lp64d -mvector-strict-align -mrvv-max-lmul=m8" } */

#define N 128

void
f1 (char *d, int c)
{
  __builtin_memset (d, c, N);
}

void
f1b (char *d)
{
  __builtin_memset (d, 0x5a, N);
}

/* { dg-final { scan-assembler-times {vse8\.v} 2 } } */
/* { dg-final { scan-assembler-not {,e16,} } } */
/* { dg-final { scan-assembler-not {,e32,} } } */
/* { dg-final { scan-assembler-not {,e64,} } } */
