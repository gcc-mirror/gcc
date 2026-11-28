/* { dg-do compile { target lp64 } } */
/* { dg-options "-O2 -masm=att" } */

int
f (volatile int *p, volatile long *q)
{
  long t = *q;
  int a = *(int *) p;
  int b = -*p;
  return (a > b ? a : b) + (int) t;
}

/* { dg-final { scan-assembler {\(%rsi\).*\(%rdi\)} } } */
