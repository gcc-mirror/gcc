/* PR tree-optimization/129130 */
/* { dg-require-effective-target mmap } */
/* { dg-require-effective-target sysconf } */
/* { dg-additional-options "-march=armv8-a+sve -msve-vector-bits=256" { target aarch64_sve256_hw } } */
/* { dg-additional-options "-march=armv8-a+sve -msve-vector-bits=512" { target aarch64_sve512_hw } } */

#include <sys/mman.h>
#include <unistd.h>
#include "tree-vect.h"

#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif

int __attribute__ ((noipa))
f8 (int *b, int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += b[8 * i] + b[8 * i + 1] + b[8 * i + 2] + b[8 * i + 3];
  return s;
}

long __attribute__ ((noipa))
f3a (long *b, int n)
{
  b = __builtin_assume_aligned (b, 64);
  long s = 0;
  for (int i = 0; i < n; i++)
    s += b[3 * i];
  return s;
}

/* Place the last element F reads just below the protected page END,
   with B aligned to A bytes.  */
#define CHECK(F, T, G, L, A)						\
  for (int n = 1; G * n * sizeof (T) <= 4096; n++)			\
    {									\
      T *b = (T *) end - (G * (n - 1) + L);				\
      T s = 0;								\
      if ((__UINTPTR_TYPE__) b % A)					\
	continue;							\
      _Pragma ("GCC novector")						\
      for (int i = 0; i < G * (n - 1) + L; i++)				\
	{								\
	  b[i] = i;							\
	  if (i % G < L)						\
	    s += i;							\
	}								\
      if (F (b, n) != s)						\
	__builtin_abort ();						\
    }

int
main (void)
{
  check_vect ();

  long pg = sysconf (_SC_PAGESIZE);
  char *m = mmap (0, 2 * pg, PROT_READ | PROT_WRITE,
		  MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (pg < 4096 || m == MAP_FAILED || mprotect (m + pg, pg, PROT_NONE))
    return 0;
  char *end = m + pg;

  CHECK (f8, int, 8, 4, 1)
  CHECK (f3a, long, 3, 1, 64)
  return 0;
}
