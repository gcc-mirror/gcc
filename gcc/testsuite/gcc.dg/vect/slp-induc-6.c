/* { dg-require-effective-target vect_int } */
/* { dg-skip-if "PR129450" { riscv*-*-* } } */
/* Lanes from 128 onwards need more than 128 bytes per vector.  */
/* { dg-additional-options "-mrvv-max-lmul=m8" { target riscv_v } } */

#include "tree-vect.h"

#define N 513

/* A two-lane SLP induction on bytes with different initial values and a
   shared step that is not constant.  For variable-length vectors, its
   start value is { x, y, x, y, ... } + s * { 0, 0, 1, 1, 2, 2, ... }, and
   the multiplier is a stepped constant whose patterns have equal bases
   and equal steps.  N is large enough that long vectors have IV lanes
   from 128 onwards.  */

/* Two elements per iteration, plus one group of slack at the end that
   the loop must not write.  */
unsigned char a[N * 2 + 2], a_ref[N * 2 + 2];

#define LOOP				\
  for (int i = 0; i < n; ++i)		\
    {					\
      out[i * 2 + 0] = x;		\
      out[i * 2 + 1] = y;		\
      x += s;				\
      y += s;				\
    }

void __attribute__ ((noipa))
f (unsigned char *__restrict out, int n, unsigned char x, unsigned char y,
   unsigned char s)
{
  LOOP
}

void __attribute__ ((noipa))
f_ref (unsigned char *__restrict out, int n, unsigned char x,
       unsigned char y, unsigned char s)
{
#pragma GCC novector
  LOOP
}

int
main (void)
{
  check_vect ();

  for (int i = 0; i < N * 2 + 2; ++i)
    a[i] = a_ref[i] = -1;

  f (a, N, 1, 3, 5);
  f_ref (a_ref, N, 1, 3, 5);

#pragma GCC novector
  for (int i = 0; i < N * 2 + 2; ++i)
    if (a[i] != a_ref[i])
      __builtin_abort ();

  return 0;
}

/* { dg-final { scan-tree-dump-not "SLP induction not supported" "vect" } } */
/* { dg-final { scan-tree-dump-times "transform induction phi" 1 "vect" { target vect_variable_length } } } */
