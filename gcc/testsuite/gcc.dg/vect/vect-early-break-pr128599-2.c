/* PR tree-optimization/128599 */
/* { dg-do run } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target mmap } */
/* { dg-require-effective-target sysconf } */
/* { dg-additional-options "-O3" } */
/* { dg-additional-options "-fdump-tree-vect-alias" { target { aarch64*-*-* && { ! aarch64_sve } } } } */

#include <sys/mman.h>
#include <unistd.h>
#include "tree-vect.h"

#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif

struct A
{
  unsigned a[128];
} __attribute__ ((aligned (128)));

__attribute__ ((noipa)) unsigned
scan (const struct A *p, unsigned x, unsigned char *n)
{
  unsigned i = 100;
  unsigned char c = 0;
  do
    {
      i--;
      c++;
    }
  while (p->a[i] != x);

  *n = c;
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

  /* The byte counter makes VF larger than the unsigned load's lane count.
     The known alignment must account for all the loads in an iteration.  */
  struct A *p = (struct A *) (memory + page);
  p->a[0] = 1;
  unsigned char count;
  if (scan (p, 1, &count) != 0 || count != 100)
    __builtin_abort ();

  munmap (memory, size);
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" { target aarch64*-*-* } } } */
/* The four vector loads are 16-byte aligned, but only the last is aligned
   to the whole 64-byte speculative read window.  */
/* { dg-final { scan-tree-dump-not "ALIGN = 64, MISALIGN = 0" "vect" { target { aarch64*-*-* && { ! aarch64_sve } } } } } */
