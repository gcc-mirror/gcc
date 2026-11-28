/* { dg-do compile } */
/* { dg-options "-O2 -mavx512bitalg -mavx512vl" } */

void
f (unsigned char *restrict r, unsigned char *restrict a)
{
  for (int i = 0; i < 64; i++)
    r[i] = __builtin_popcountg ((unsigned char) ~a[i]);
}

void
g (unsigned short *restrict r, unsigned short *restrict a)
{
  for (int i = 0; i < 64; i++)
    r[i] = __builtin_popcountg ((unsigned short) ~a[i]);
}

/* { dg-final { scan-assembler "vpopcntb" } } */
/* { dg-final { scan-assembler "vpopcntw" } } */
