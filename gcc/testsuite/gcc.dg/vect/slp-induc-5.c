/* { dg-require-effective-target vect_float } */
/* { dg-additional-options "-ffast-math" } */

#include "tree-vect.h"

#define N 101

/* A two-lane float SLP induction with loop-invariant steps.  For
   variable-length vectors, the stepped multiplier is built from integers
   and converted, since only integer VECTOR_CSTs can be stepped.  All
   values are exactly representable, so the vectorized loop, which
   computes init + step * k, matches the scalar one, which adds the step
   k times.  */

/* Two elements per iteration, plus one group of slack at the end that
   the loop must not write.  */
float a[N * 2 + 2], a_ref[N * 2 + 2];

#define LOOP				\
  for (int i = 0; i < n; ++i)		\
    {					\
      out[i * 2 + 0] = l0;		\
      out[i * 2 + 1] = l1;		\
      l0 += s0;				\
      l1 += s1;				\
    }

void __attribute__ ((noipa))
f (float *__restrict out, int n, float s0, float s1)
{
  float l0 = 1.5f, l1 = -2.0f;
  LOOP
}

/* The same loop, not vectorized.  */

void __attribute__ ((noipa))
f_ref (float *__restrict out, int n, float s0, float s1)
{
  float l0 = 1.5f, l1 = -2.0f;
#pragma GCC novector
  LOOP
}

int
main (void)
{
  check_vect ();

#pragma GCC novector
  for (int i = 0; i < N * 2 + 2; ++i)
    a[i] = a_ref[i] = -1.0f;

  f (a, N, 0.5f, -0.25f);
  f_ref (a_ref, N, 0.5f, -0.25f);

#pragma GCC novector
  for (int i = 0; i < N * 2 + 2; ++i)
    if (a[i] != a_ref[i])
      __builtin_abort ();

  return 0;
}

/* For variable-length vectors, one two-lane induction rather than two
   single-lane ones.  */
/* { dg-final { scan-tree-dump-not "SLP induction not supported" "vect" } } */
/* { dg-final { scan-tree-dump-times "transform induction phi" 1 "vect" { target vect_variable_length } } } */
