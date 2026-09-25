/* { dg-do compile } */
/* { dg-options "-O2 -march=rv64gcv -mabi=lp64d -mvector-strict-align -mrvv-max-lmul=m8" } */

#define N 128

void
f1 (char *d, char *s)
{
  __builtin_memcpy (__builtin_assume_aligned (d, 16), s, N);
}

void
f1b (char *d, char *s)
{
  __builtin_memcpy (d, __builtin_assume_aligned (s, 16), N);
}

void
f2 (char *d, char *s)
{
  __builtin_memcpy (__builtin_assume_aligned (d, 16),
		    __builtin_assume_aligned (s, 2), N);
}

void
f4 (char *d, char *s)
{
  __builtin_memcpy (__builtin_assume_aligned (d, 4),
		    __builtin_assume_aligned (s, 16), N);
}

void
f8 (char *d, char *s)
{
  __builtin_memcpy (__builtin_assume_aligned (d, 8),
		    __builtin_assume_aligned (s, 8), N);
}

/* { dg-final { scan-assembler-times {vle8\.v} 2 } } */
/* { dg-final { scan-assembler-times {vse8\.v} 2 } } */
/* { dg-final { scan-assembler-times {vle16\.v} 1 } } */
/* { dg-final { scan-assembler-times {vse16\.v} 1 } } */
/* { dg-final { scan-assembler-times {vle32\.v} 1 } } */
/* { dg-final { scan-assembler-times {vse32\.v} 1 } } */
/* { dg-final { scan-assembler-times {vle64\.v} 1 } } */
/* { dg-final { scan-assembler-times {vse64\.v} 1 } } */
