/* PR middle-end/129455 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

#include <errno.h>
#include <stdlib.h>

void do_not_optimize_away ();

int
main ()
{
  void *volatile p;
  void *q;
  errno = 0;
  volatile size_t s = -1;
#if _POSIX_C_SOURCE >= 200112L
  posix_memalign (&q, 64, s);
#else
  errno = 1;
#endif
  if (errno != 0)
    do_not_optimize_away ();
  p = q;
}

/* { dg-final { scan-tree-dump "do_not_optimize_away" "optimized" } } */
