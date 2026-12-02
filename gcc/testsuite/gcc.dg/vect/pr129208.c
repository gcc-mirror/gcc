/* { dg-require-effective-target bitint } */
/* { dg-additional-options "-std=gnu23" } */

#include "tree-vect.h"

#define N 8

char a[N];
short b[N], c[N];

/* The product is 34 bits wide and the shift is by 18, so the result is not
   the high half of a 16 x 16 bit multiplication.  */
__attribute__((noipa)) void
f (void)
{
  for (int i = 0; i < N - 1; i++)
    b[i] = (((unsigned _BitInt(16)) a[i] << 15) * (_BitInt(34)) 65535) >> 18;
}

/* Likewise for a 40-bit product shifted by 24.  */
__attribute__((noipa)) void
g (void)
{
  for (int i = 0; i < N - 1; i++)
    c[i] = (((unsigned _BitInt(16)) a[i] << 15) * (_BitInt(40)) 65535) >> 24;
}

int
main (void)
{
  check_vect ();

  for (int i = 0; i < N; i++)
    {
      a[i] = 1;
      asm volatile ("" ::: "memory");
    }
  f ();
  g ();
  for (int i = 0; i < N - 1; i++)
    if (b[i] != 8191 || c[i] != 127)
      __builtin_abort ();
  return 0;
}

/* Neither product has twice the width of the multiplication operands, so
   the high-part multiply pattern must not be used for either loop.  */
/* { dg-final { scan-tree-dump-not "vect_recog_mulhs_pattern: detected" "vect" } } */
