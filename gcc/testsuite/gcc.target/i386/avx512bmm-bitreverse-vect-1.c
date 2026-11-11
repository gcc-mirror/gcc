/* { dg-do compile } */
/* { dg-options "-O3 -mavx512bmm -mavx512vl -mprefer-vector-width=512 --param vect-partial-vector-usage=0 -fdump-tree-vect-details" } */
/* { dg-final { scan-tree-dump-times "optimized: loop vectorized" 4 "vect" } } */
/* { dg-final { scan-assembler-times "vbitrevb\[^\n\r\]*%zmm" 4 } } */
/* { dg-final { scan-assembler-times "vpshufb\[^\n\r\]*%zmm" 3 } } */

void
br8 (unsigned char *__restrict a, unsigned char *__restrict b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_bitreverse8 (b[i]);
}

void
br16 (unsigned short *__restrict a, unsigned short *__restrict b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_bitreverse16 (b[i]);
}

void
br32 (unsigned int *__restrict a, unsigned int *__restrict b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_bitreverse32 (b[i]);
}

void
br64 (unsigned long long *__restrict a, unsigned long long *__restrict b,
      int n)
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_bitreverse64 (b[i]);
}
