/* { dg-require-effective-target vect_int } */

#include "tree-vect.h"

#define N 101

/* A four-lane SLP induction in which every lane is the same scalar IV,
   with constant init 0 and step 4; the per-lane offsets live in the
   PLUS_EXPRs above it.  The offsets start at 1 because i + 0 would fold
   to i, so lane 0 would compare the PHI directly and the group would
   split before an induction node formed.  */

/* Four elements per iteration, plus one group of slack at the end that
   the loop must not write.  */
int a[N * 4 + 4], a_ref[N * 4 + 4];

#define LOOP				\
  for (int i = 0; i < n; i += 4)	\
    {					\
      out[i + 0] = (i + 1 < m);		\
      out[i + 1] = (i + 2 < m);		\
      out[i + 2] = (i + 3 < m);		\
      out[i + 3] = (i + 4 < m);		\
    }

void __attribute__ ((noipa))
f (int *out, int n, int m)
{
  LOOP
}

/* The same loop, not vectorized.  */

void __attribute__ ((noipa))
f_ref (int *out, int n, int m)
{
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

  /* M is in the middle of the range, so both results occur.  */
  f (a, N * 4, N * 2 + 1);
  f_ref (a_ref, N * 4, N * 2 + 1);

#pragma GCC novector
  for (int i = 0; i < N * 4 + 4; ++i)
    if (a[i] != a_ref[i])
      __builtin_abort ();

  return 0;
}

/* For variable-length vectors, the scheduled tree must keep the
   four-lane induction node rather than falling back to single-lane SLP.  */
/* { dg-final { scan-tree-dump-not "SLP induction not supported" "vect" } } */
/* { dg-final { scan-tree-dump {scheduling SLP instances ===.*stmt 3 i_[0-9]+ = PHI} "vect" { target vect_variable_length } } } */
