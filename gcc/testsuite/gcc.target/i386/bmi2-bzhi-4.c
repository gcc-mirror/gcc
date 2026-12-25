/* { dg-do run { target { { ! ia32 } && { bmi2 && mmap } } } } */
/* { dg-options "-O2 -mbmi2" } */

#include <sys/mman.h>
#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif
#include "bmi2-check.h"

__attribute__ ((noipa)) unsigned long long
f1 (long long *a, unsigned long long n)
{
  return (*a >> 32) & (unsigned long long) ((1u << (unsigned) n) - 1u);
}

__attribute__ ((noipa)) unsigned long long
f2 (int *a, unsigned long long n)
{
  return *a & (unsigned long long) ((1u << (unsigned) n) - 1u);
}

__attribute__ ((noipa)) unsigned long long
f3 (unsigned *a, unsigned long long n)
{
  return *a & ~(-1u << (unsigned) n);
}

__attribute__ ((noipa)) unsigned long long
f4 (unsigned long long a, unsigned long long n)
{
  return (unsigned) a & ~(-1u << (unsigned) n);
}

static void
bmi2_test (void)
{
  char *p = mmap (0, 8192, PROT_READ | PROT_WRITE,
		  MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (p == MAP_FAILED || mprotect (p + 4096, 4096, PROT_NONE))
    return;

  /* No access past *Q.  */
  long long *q = (long long *) (p + 4096) - 1;
  __builtin_memset (q, -1, sizeof (*q));
  for (int i = 0; i < 32; i++)
    {
      unsigned long long m = (1ull << i) - 1, n = 0xa5a5a5a500000000ull + i;
      if (f1 (q, n) != m || f2 ((int *) q + 1, n) != m
	  || f3 ((unsigned *) q + 1, n) != m || f4 (-1, n) != m)
	abort ();
    }
}
