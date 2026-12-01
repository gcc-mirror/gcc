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

struct A
{
  unsigned a[512];
} __attribute__ ((aligned (256)));

__attribute__ ((noipa)) long
scan (const struct A *p, unsigned short *count)
{
  unsigned short c = 0;
  long i = 100;
  while (p->a[4 * i] != 1)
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

  unsigned long size = page + sizeof (struct A);
  char *memory = mmap (0, size, PROT_READ | PROT_WRITE,
		       MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (memory == MAP_FAILED || mprotect (memory, page, PROT_NONE))
    return 0;

  /* Peeling cannot align this group: each iteration moves by 16 bytes,
     but the speculative read window starts 4 bytes past a multiple of 16.  */
  struct A *p = (struct A *) (memory + page);
  p->a[0] = 1;
  unsigned short count;
  if (scan (p, &count) != 0 || count != 100)
    __builtin_abort ();

  munmap (memory, size);
  return 0;
}
