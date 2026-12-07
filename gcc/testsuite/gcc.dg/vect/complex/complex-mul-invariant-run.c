/* { dg-require-effective-target arm_v8_3a_complex_neon_hw { target { aarch64*-*-* arm*-*-* } } } */
/* { dg-add-options arm_v8_3a_complex_neon } */
/* { dg-additional-options "-ffast-math" } */

/* Lanes 2 and 3 of each group are not a complex multiplication by an
   invariant, unless p == ci and q == cr.  */

#include "../tree-vect.h"

#define N 64

#define DEF(T)								\
  __attribute__((noipa)) void						\
  f_##T (T *restrict d, T *restrict a, T br, T bi, T cr, T ci, T p, T q, \
	 int n)								\
  {									\
    for (int i = 0; i < n; i += 4)					\
      {									\
	d[i] = a[i] * br - a[i + 1] * bi;				\
	d[i + 1] = a[i] * bi + a[i + 1] * br;				\
	d[i + 2] = a[i + 2] * cr - a[i + 3] * p;			\
	d[i + 3] = a[i + 2] * ci + a[i + 3] * q;			\
      }									\
  }

#define CHECK(T)							\
  do									\
    {									\
      T a[N], d[N];							\
      for (int i = 0; i < N; i++)					\
	a[i] = i + 1;							\
      f_##T (d, a, 2, 3, 5, 7, 11, 13, N);				\
      _Pragma ("GCC novector")						\
      for (int i = 0; i < N; i += 4)					\
	if (d[i] != a[i] * 2 - a[i + 1] * 3				\
	    || d[i + 1] != a[i] * 3 + a[i + 1] * 2			\
	    || d[i + 2] != a[i + 2] * 5 - a[i + 3] * 11			\
	    || d[i + 3] != a[i + 2] * 7 + a[i + 3] * 13)		\
	  __builtin_abort ();						\
    }									\
  while (0)

DEF (float)
DEF (double)

int
main (void)
{
  check_vect ();
  CHECK (float);
  CHECK (double);
  return 0;
}
