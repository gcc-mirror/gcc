/* { dg-do run } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */
/* { dg-additional-options "-O3" } */

#include "tree-vect.h"

#define N 1000

static short a[N], b[N];

/* The store changes a[i] after X has been read.  An early exit must
   return the old value, including when the loop is vectorized.  */
__attribute__ ((noipa)) static short
f (void)
{
  for (unsigned short i = 0; i < N; ++i)
    {
      short x = a[i];
      a[i] = 8;
      if (b[i])
	return x;
    }

  return 0;
}

static void
check (int exit)
{
  for (int i = 0; i < N; ++i)
    a[i] = 3;

  if (exit >= 0)
    b[exit] = 1;

  if (f () != (exit >= 0 ? 3 : 0))
    __builtin_abort ();

  if (exit >= 0)
    b[exit] = 0;
}

int
main (void)
{
  check_vect ();

  check (0);
  check (7);
  check (8);
  check (15);
  check (16);
  check (N - 1);
  check (-1);
  return 0;
}

/* { dg-final { scan-tree-dump "epilog loop required" "vect" { target aarch64*-*-* } } } */
/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" { target aarch64*-*-* } } } */
