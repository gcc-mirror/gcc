/* { dg-require-effective-target vect_int } */
/* { dg-skip-if "PR129449" { riscv*-*-* } } */

#include "tree-vect.h"

#define N 101

/* A four-lane SLP induction with a different constant init and a
   different constant step in every lane.  */

/* Four elements per iteration, plus one group of slack at the end that
   the loop must not write.  */
int a[N * 4 + 4], a_ref[N * 4 + 4];

#define LOOP				\
  for (int i = 0; i < n; ++i)		\
    {					\
      out[i * 4 + 0] = l0;		\
      out[i * 4 + 1] = l1;		\
      out[i * 4 + 2] = l2;		\
      out[i * 4 + 3] = l3;		\
      l0 += 1;				\
      l1 += 3;				\
      l2 -= 2;				\
      l3 += 7;				\
    }

void __attribute__ ((noipa))
f (int *__restrict out, int n)
{
  int l0 = 5, l1 = -2, l2 = 11, l3 = 0;
  LOOP
}

/* The same loop, not vectorized.  */

void __attribute__ ((noipa))
f_ref (int *__restrict out, int n)
{
  int l0 = 5, l1 = -2, l2 = 11, l3 = 0;
#pragma GCC novector
  LOOP
}

int
main (void)
{
  check_vect ();

#pragma GCC novector
  for (int i = 0; i < N * 4 + 4; ++i)
    a[i] = a_ref[i] = -1;

  f (a, N);
  f_ref (a_ref, N);

#pragma GCC novector
  for (int i = 0; i < N * 4 + 4; ++i)
    if (a[i] != a_ref[i])
      __builtin_abort ();

  return 0;
}

/* For variable-length vectors, one four-lane induction rather than four
   single-lane ones.  */
/* { dg-final { scan-tree-dump-not "SLP induction not supported" "vect" } } */
/* { dg-final { scan-tree-dump-times "transform induction phi" 1 "vect" { target vect_variable_length } } } */
