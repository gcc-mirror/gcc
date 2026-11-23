/* PR tree-optimization/125672 */
/* { dg-do compile } */
/* { dg-require-effective-target label_values } */
/* { dg-require-effective-target indirect_jumps } */
/* { dg-require-effective-target nonlocal_goto } */
/* { dg-options "-O2" } */

#include <setjmp.h>

void *g (void *);
void h (int);

/* An arm that reaches the join through an abnormal edge does not make a
   diamond.  */

int
f1 (int c, int p, int q)
{
  void *t = g (&&L);
  if (c)
    goto *t;
 L:
  h (0);
  h (0);
  return (c ? p : q) * p;
}

int
f2 (int c, int q)
{
  void *t = g (&&L);
  if (c)
    goto *t;
 L:
  h (0);
  h (0);
  return c ? 1234 : q;
}

/* The result of the later PHI occurs in an abnormal PHI.  Its live range
   must not start at the earlier join, where the previous value of Y is
   still live.  */

jmp_buf buf;

int
f3 (int c, int d, int a, int b, int p, int q)
{
  int y = d;
  if (setjmp (buf))
    return y;
  int x = c > 0 ? a : b;
  h (y);
  y = c > 0 ? p : q;
  h (y);
  return x + y;
}
