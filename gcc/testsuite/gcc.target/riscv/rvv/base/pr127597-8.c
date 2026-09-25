/* { dg-do compile } */
/* { dg-options "-O2 -march=rv64gc_zve32x_zvl128b -mabi=lp64d -mno-vector-strict-align -mrvv-max-lmul=m8" } */

#define N 128

void
f8 (char *d, int c)
{
  __builtin_memset (__builtin_assume_aligned (d, 8), c, N);
}

void
f16 (char *d)
{
  __builtin_memset (__builtin_assume_aligned (d, 16), 0x5a, N);
}

/* { dg-final { scan-assembler-not {,e64,} } } */
