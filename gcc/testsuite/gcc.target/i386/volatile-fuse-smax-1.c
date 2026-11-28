/* { dg-do compile { target lp64 } } */
/* { dg-options "-O2 -msse4.1 -masm=att" } */

typedef int v4si __attribute__ ((vector_size (16)));

int
f (volatile int *p)
{
  int a = *p;
  int b = -*p;
  return a > b ? a : b;
}

int
g (volatile int *p)
{
  int a = -*p;
  int b = *p;
  return a > b ? a : b;
}

int
h (volatile int *p)
{
  int b = *p;
  int a = -*p;
  return b < a ? a : b;
}

long
gl (volatile long *p)
{
  long a = -*p;
  long b = *p;
  return a > b ? a : b;
}

v4si
gv (volatile v4si *p)
{
  v4si a = -*p;
  v4si b = *p;
  return __builtin_ia32_pmaxsd128 (a, b);
}

/* { dg-final { scan-assembler-times "\\(%rdi\\)" 10 } } */
