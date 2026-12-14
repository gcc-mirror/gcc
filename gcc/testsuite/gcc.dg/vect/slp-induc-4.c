/* { dg-require-effective-target vect_int } */

#include "tree-vect.h"

#define N 101

/* A two-lane SLP induction whose initial values and steps are
   loop-invariant but not constant.  For variable-length vectors, the
   initial value and step vectors are built with
   duplicate_and_interleave.  */

/* Two elements per iteration, plus one group of slack at the end that
   the loop must not write.  */
int a[N * 2 + 2], a_ref[N * 2 + 2];

#define LOOP				\
  for (int i = 0; i < n; ++i)		\
    {					\
      out[i * 2 + 0] = l0;		\
      out[i * 2 + 1] = l1;		\
      l0 += s0;				\
      l1 += s1;				\
    }

void __attribute__ ((noipa))
f (int *__restrict out, int n, int b0, int b1, int s0, int s1)
{
  int l0 = b0, l1 = b1;
  LOOP
}

/* The same loop, not vectorized.  */

void __attribute__ ((noipa))
f_ref (int *__restrict out, int n, int b0, int b1, int s0, int s1)
{
  int l0 = b0, l1 = b1;
#pragma GCC novector
  LOOP
}

static void
check (int b0, int b1, int s0, int s1)
{
#pragma GCC novector
  for (int i = 0; i < N * 2 + 2; ++i)
    a[i] = a_ref[i] = -1;

  f (a, N, b0, b1, s0, s1);
  f_ref (a_ref, N, b0, b1, s0, s1);

#pragma GCC novector
  for (int i = 0; i < N * 2 + 2; ++i)
    if (a[i] != a_ref[i])
      __builtin_abort ();
}

int
main (void)
{
  check_vect ();

  check (3, -7, 2, -5);
  check (100, 0, -3, 11);

  return 0;
}

/* For variable-length vectors, one two-lane induction rather than two
   single-lane ones.  */
/* { dg-final { scan-tree-dump-not "SLP induction not supported" "vect" } } */
/* { dg-final { scan-tree-dump-times "transform induction phi" 1 "vect" { target vect_variable_length } } } */
