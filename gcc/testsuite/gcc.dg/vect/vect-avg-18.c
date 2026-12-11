/* PR tree-optimization/129427 */
/* { dg-additional-options "-O2 -Wno-psabi" } */
/* { dg-require-effective-target vect_int } */

/* Test that vect_recog_average_pattern does not truncate a wider operand
   to a narrower new_type when vect_narrow_unprom_to_range has narrowed
   unprom[i].type based on the COND_EXPR false-branch range, while the
   actual unprom[i].op (the COND_EXPR result) can hold values wider than
   that narrowed type.  */

#include "tree-vect.h"

#define N 17

unsigned char a[N];
unsigned short c[N];

void __attribute__ ((noipa))
test (void)
{
  for (int i = 0; i < N; i++)
    c[i] = a[i] + (c[i] ? c[i] : (unsigned long long)a[i] / 7) + 1 >> 1;
}

int
main (void)
{
  check_vect ();

  for (int i = 0; i < N; i++)
    {
      a[i] = 0;
      c[i] = 0xb83d;
    }

  test ();

  /* With a[i]=0 and c[i]=0xb83d (non-zero), each element should be
     (0 + 0xb83d + 1) >> 1 = 0x5c1f = 23583.  A truncation bug would
     instead compute (0 + (uchar)0xb83d + 1) >> 1 = (0 + 0x3d + 1) >> 1
     = 0x1f = 31.  */
  for (int i = 0; i < N; i++)
    if (c[i] != 23583)
      __builtin_abort ();

  return 0;
}
