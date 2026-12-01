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

#ifndef INPUT_OFFSET
#define INPUT_OFFSET 0
#endif

struct A
{
  unsigned a[128];
} __attribute__ ((aligned (128)));

__attribute__ ((noipa)) unsigned
scan (const struct A *p, const struct A *q, unsigned x, unsigned char *n)
{
  unsigned i = 100;
  unsigned char c = 0;
  do
    {
      i--;
      c++;
    }
  while ((p->a[i] | q->a[i + INPUT_OFFSET]) != x);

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

  unsigned long size = 3 * page + sizeof (struct A);
  char *memory = mmap (0, size, PROT_READ | PROT_WRITE,
		       MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (memory == MAP_FAILED
      || mprotect (memory, page, PROT_NONE)
      || mprotect (memory + 2 * page, page, PROT_NONE))
    return 0;

  /* Both inputs need their speculative read windows to be aligned.  */
  struct A *p = (struct A *) (memory + page);
  struct A *q = (struct A *) (memory + 3 * page);
  p->a[0] = 1;
  unsigned char count;
  if (scan (p, q, 1, &count) != 0 || count != 100)
    __builtin_abort ();

  munmap (memory, size);
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" { target aarch64*-*-* } } } */
