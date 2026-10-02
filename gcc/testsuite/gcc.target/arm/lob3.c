/* Check that GCC does not generate Armv8.1-M low over head loop instructions
   if causes VFP emulation library calls to happen inside the loop.  */
/* { dg-do compile } */
/* { dg-require-effective-target arm_arch_v8_1m_main_ok } */
/* { dg-require-effective-target arm_soft_ok } */
/* { dg-options "-O3 --save-temps -mfloat-abi=soft" } */
/* { dg-add-options arm_arch_v8_1m_main } */
#include <stdlib.h>
#include "lob.h"

double a[N];
double b[N];
double c[N];

int
main (void)
{
  for (int i = 0; i < N; i++)
    {
      a[i] = i;
      b[i] = i * 2;
      c[i] = a[i] + b[i];
    }

  return 0;
}
/* { dg-final { scan-assembler-not {dls\s\S*,\s\S*} } } */
/* { dg-final { scan-assembler-not {le\slr,\s\S*} } } */
