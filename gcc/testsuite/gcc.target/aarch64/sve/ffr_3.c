/* { dg-do compile } */

/* { dg-options "-O3 -fdump-tree-vect-details --param=aarch64-autovec-mode=VNx4QI --param=vect-hssr-usage=3" } */
// Select VNx4QI specifically to test widening loads

#include <stdint.h>

int foo (char *restrict a, char *restrict b, int N) {
  for (int i = 0; i < N; i++)
   {
     if (a[i] + b[i] == 0)
       return 1;
   }
   return 0;
}

/* { dg-final { scan-tree-dump "Analysis succeeded with vector mode VNx4QI and HSSR" "vect" } } */
/* Check it actually uses the widening loads as desired.  */
/* { dg-final { scan-assembler-times {\tldff1b\tz[0-9]+\.s, p[0-9]+/z,} 2 } } */
/* Check it doesn't try extend the already extended loads.  */
/* { dg-final { scan-assembler-not {\tuxtb\tz[0-9]+\.h, p[0-9]+/m,} } } */
