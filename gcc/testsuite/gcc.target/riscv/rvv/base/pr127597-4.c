/* { dg-do compile } */
/* { dg-options "-O2 -march=rv64gc_zve32x_zvl128b -mabi=lp64d -mvector-strict-align -mrvv-max-lmul=m8" } */

#define N 128

void
f8 (char *d, char *s)
{
  __builtin_memcpy (__builtin_assume_aligned (d, 8),
		    __builtin_assume_aligned (s, 8), N);
}

void
f16 (char *d, char *s)
{
  __builtin_memcpy (__builtin_assume_aligned (d, 16),
		    __builtin_assume_aligned (s, 16), N);
}

/* { dg-final { scan-assembler-times {vle32\.v} 2 } } */
/* { dg-final { scan-assembler-times {vse32\.v} 2 } } */
/* { dg-final { scan-assembler-not {,e64,} } } */
