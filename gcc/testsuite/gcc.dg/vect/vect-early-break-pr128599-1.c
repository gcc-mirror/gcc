/* PR tree-optimization/128599 */
/* { dg-do run } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_double } */
/* { dg-require-effective-target mmap } */
/* { dg-require-effective-target sysconf } */
/* { dg-additional-options "-O3" } */

#include <sys/mman.h>
#include <unistd.h>
#include "tree-vect.h"

#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif

__attribute__ ((noipa)) int
scan (double *a, int n)
{
  int j = n - 1;
  while (a[j] == 0)
    j--;

  return j;
}

int
main (void)
{
  check_vect ();

  long page = sysconf (_SC_PAGESIZE);
  if (page <= 0)
    return 0;

  /* Anonymous mappings are zero-filled.  Leave room to vary the alignment
     of the input without changing the number of elements scanned.  */
  unsigned long size = page + 144 * sizeof (double);
  char *memory = mmap (0, size, PROT_READ | PROT_WRITE,
		       MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (memory == MAP_FAILED || mprotect (memory, page, PROT_NONE))
    return 0;

  double *a = (double *) (memory + page);
  for (int off = 0; off < 16; off++)
    {
      /* Stop at the first element.  No vector iteration may read the
	 protected page before the input.  */
      a[off] = 1;
      if (scan (a + off, 128) != 0)
	__builtin_abort ();
    }

  munmap (memory, size);
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" { target aarch64*-*-* } } } */
