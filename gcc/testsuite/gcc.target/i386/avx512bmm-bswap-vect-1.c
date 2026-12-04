/* { dg-do compile } */
/* { dg-options "-O3 -mavx512bmm -mavx512vl -mprefer-vector-width=512 --param vect-partial-vector-usage=0 -fdump-tree-vect-details" } */
/* { dg-final { scan-tree-dump-times "optimized: loop vectorized using 64 byte vectors" 3 "vect" } } */
/* { dg-final { scan-tree-dump-times "vectorized 0 loops in function" 2 "vect" { target int128 } } } */
/* { dg-final { scan-tree-dump-times "scalar_type: __int128 unsigned" 4 "vect" { target int128 } } } */
/* { dg-final { scan-assembler-times "vpshufb\[^\n\r\]*%zmm" 3 } } */

/* __int128 has no vector type, so the 128-bit loops stay scalar.  */

void
bs16 (unsigned short *__restrict a, unsigned short *__restrict b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_bswap16 (b[i]);
}

void
bs32 (unsigned int *__restrict a, unsigned int *__restrict b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_bswap32 (b[i]);
}

void
bs64 (unsigned long long *__restrict a, unsigned long long *__restrict b,
      int n)
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_bswap64 (b[i]);
}

#ifdef __SIZEOF_INT128__
void
bs128 (unsigned __int128 *__restrict a, unsigned __int128 *__restrict b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_bswap128 (b[i]);
}

void
br128 (unsigned __int128 *__restrict a, unsigned __int128 *__restrict b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_bitreverse128 (b[i]);
}
#endif
