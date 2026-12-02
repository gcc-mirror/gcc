/* { dg-do compile } */
/* { dg-options "-O2 -fasynchronous-unwind-tables" } */
/* { dg-require-effective-target cfi } */

#include <arm_sve.h>

void g (svint32_t *, svint32_t *, int *);

int
f (int n)
{
  svint32_t a, b;
  int big[100];
  g (&a, &b, big);
  return big[n];
}

/* { dg-final { scan-assembler {\taddvl\tsp, sp, #2\n\t\.cfi_def_cfa 31, 432\n} } } */
/* { dg-final { scan-assembler-not {\.cfi_def_cfa_offset 432} } } */
