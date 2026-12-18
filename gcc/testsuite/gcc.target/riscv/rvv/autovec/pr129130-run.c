/* PR tree-optimization/129130 */
/* { dg-do run { target *-*-linux* *-*-gnu* *-*-uclinux* } } */
/* { dg-require-effective-target riscv_v_ok } */
/* { dg-require-effective-target rv64 } */
/* { dg-options "-march=rv64gcv -mabi=lp64d -O3" } */

#include <sys/mman.h>
#include <unistd.h>

#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif

unsigned __attribute__ ((noipa))
f (signed char *p, int n)
{
  unsigned s1 = 0, s2 = 0, s3 = 0;
  for (int i = 0; i < n; i++)
    {
      s1 += p[5 * i + 1];
      s2 += p[5 * i + 2];
      s3 += p[5 * i + 3];
    }
  return s1 ^ (s2 << 8) ^ (s3 << 16);
}

int
main (void)
{
  long pg = sysconf (_SC_PAGESIZE);
  char *m = mmap (0, 2 * pg, PROT_READ | PROT_WRITE,
		  MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (m == MAP_FAILED || mprotect (m + pg, pg, PROT_NONE))
    return 0;

  /* The last element F reads is the last byte before the protected page.  */
  for (int n = 1; n < 40; n++)
    if (f ((signed char *) m + pg - (5 * n - 1), n) != 0)
      __builtin_abort ();
  return 0;
}
