/* { dg-do compile } */
/* { dg-options "-O3 -fdump-tree-vect-details --save-temps --param=vect-hssr-usage=3" } */

#include <stdint.h>

int foo (int *restrict a, int *restrict b, int N) {
  for (int i = 0; i < N; i++)
   {
     if (a[i] == b[i])
       return 1;
   }
   return 0;
}

/* { dg-final { scan-tree-dump "Analysis succeeded with vector mode VNx4SI and HSSR" "vect" } } */
/* { dg-final { scan-assembler-times {\tldff1w\tz[0-9]+\.s, p[0-9]+/z,} 2 } } */
