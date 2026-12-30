/* { dg-require-effective-target indirect_jumps } */
/* { dg-options "-O -fopenmp -fdump-tree-optimized" } */

#include <setjmp.h>

jmp_buf buf;
void bar (int);

void
foo (int *pc)
{
  __label__ a, b, c;
  void *table[] = {
    &&a,
    &&b,
    &&c
  };

  goto *table[*pc++];

 a:
  setjmp (buf);
  goto *table[*pc++];

 b:
  #pragma omp parallel
  for (int i = 0; i < 100; ++i)
    bar (i);
  goto *table[*pc++];

 c:
  bar (-1);
  return;
}

/* { dg-final { scan-tree-dump {\.ABNORMAL_DISPATCHER} optimized } } */
