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
scan (const unsigned *a, long n, unsigned char *count)
{
  unsigned char c = 0;
  long i = n;
  while (a[4 * i] != 1)
    {
      --i;
      ++c;
    }

  *count = c;
  return i;
}

int
main (void)
{
  check_vect ();

  long page = sysconf (_SC_PAGESIZE);
  if (page <= 0)
    return 0;

  unsigned long size = page + (64 + 4 * 128) * sizeof (unsigned);
  char *memory = mmap (0, size, PROT_READ | PROT_WRITE,
		       MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (memory == MAP_FAILED || mprotect (memory, page, PROT_NONE))
    return 0;

  /* Each iteration loads a group of four unsigned elements.  The byte
     counter also makes VF larger than the unsigned vector's lane count.  */
  unsigned *a = (unsigned *) (memory + page);
  for (unsigned off = 0; off < 64; ++off)
    {
      a[off] = 1;
      unsigned char count;
      if (scan (a + off, 100, &count) != 0 || count != 100)
	__builtin_abort ();
    }

  munmap (memory, size);
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" { target aarch64*-*-* } } } */
