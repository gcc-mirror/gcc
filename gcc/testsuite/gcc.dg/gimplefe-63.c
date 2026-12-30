/* { dg-require-effective-target indirect_jumps } */
/* { dg-options "-O -fgimple -fdump-tree-optimized" } */

#include <setjmp.h>

jmp_buf buf;
void bar (int);

void __GIMPLE() f (int x)
{
  if (x == 1)
    goto bb2;
  else
    goto bb3;

 bb2:
  setjmp (buf);

 bb3:
  bar (x);
}

void __GIMPLE() g ()
{
  int x;

  x = setjmp (buf);
  bar (x);
}

/* { dg-final { scan-tree-dump-times {\.ABNORMAL_DISPATCHER} 2 optimized } } */
