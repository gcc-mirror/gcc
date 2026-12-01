/* PR tree-optimization/128599 */
/* { dg-do run } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target mmap } */
/* { dg-require-effective-target sysconf } */
/* { dg-additional-options "-O3" } */

#include <sys/mman.h>
#include <unistd.h>
#include "tree-vect.h"

#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif

__attribute__ ((noipa)) long
scan (const unsigned *a, long s, unsigned x, long lo, unsigned char *n)
{
  unsigned char k = 0;
  long i;
  for (i = s; i > lo; i--)
    {
      if (a[i] == x)
	break;

      k++;
    }

  *n = k;
  return i;
}

int
main (void)
{
  check_vect ();

  long page = sysconf (_SC_PAGESIZE);
  if (page <= 0)
    return 0;

  unsigned long size = page + 144 * sizeof (unsigned);
  char *memory = mmap (0, size, PROT_READ | PROT_WRITE,
		       MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (memory == MAP_FAILED || mprotect (memory, page, PROT_NONE))
    return 0;

  unsigned *a = (unsigned *) (memory + page);
  for (int off = 0; off < 16; off++)
    {
      a[off] = 1;
      unsigned char count;

      /* The early exit must stop at element zero before the counting
	 exit, without reading the preceding protected page.  */
      if (scan (a + off, 99, 1, -1000, &count) != 0 || count != 99)
	__builtin_abort ();
    }

  munmap (memory, size);
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" { target aarch64*-*-* } } } */
