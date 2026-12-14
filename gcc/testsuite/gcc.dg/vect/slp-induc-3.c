/* { dg-require-effective-target vect_int } */

#include "tree-vect.h"

#define N 101

/* A two-lane SLP induction in a loop whose vectorization factor comes
   from narrower data.  One vector of bytes spans four times as many
   iterations as one vector of ints, so each iteration needs several
   vectors of the induction, each nunits / 2 iterations ahead of the
   one before.  */

/* Two elements per iteration, plus one group of slack at the end that
   the loop must not write.  */
int a[N * 2 + 2], a_ref[N * 2 + 2];
signed char b[N * 2 + 2], b_ref[N * 2 + 2];

#define LOOP				\
  for (int i = 0; i < n; ++i)		\
    {					\
      out[i * 2 + 0] = x;		\
      out[i * 2 + 1] = y;		\
      bytes[i * 2 + 0] += 1;		\
      bytes[i * 2 + 1] += 2;		\
      x += 3;				\
      y += 7;				\
    }

void __attribute__ ((noipa))
f (int *__restrict out, signed char *__restrict bytes, int n)
{
  int x = 0, y = 100;
  LOOP
}

/* The same loop, not vectorized.  */

void __attribute__ ((noipa))
f_ref (int *__restrict out, signed char *__restrict bytes, int n)
{
  int x = 0, y = 100;
#pragma GCC novector
  LOOP
}

int
main (void)
{
  check_vect ();

#pragma GCC novector
  for (int i = 0; i < N * 2 + 2; ++i)
    {
      a[i] = a_ref[i] = -1;
      b[i] = b_ref[i] = i % 64;
    }

  f (a, b, N);
  f_ref (a_ref, b_ref, N);

#pragma GCC novector
  for (int i = 0; i < N * 2 + 2; ++i)
    if (a[i] != a_ref[i] || b[i] != b_ref[i])
      __builtin_abort ();

  return 0;
}

/* For variable-length vectors, one two-lane induction rather than two
   single-lane ones.  */
/* { dg-final { scan-tree-dump-not "SLP induction not supported" "vect" } } */
/* { dg-final { scan-tree-dump-times "transform induction phi" 1 "vect" { target vect_variable_length } } } */
