/* { dg-add-options vect_hssr } */
/* { dg-do compile } */
/* { dg-additional-options "-O2" } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_hssr } */

/* Check we use HSSR at O2. */

#include <stdint.h>

int foo (int *restrict a, int *restrict b, int N) {
  for (int i = 0; i < N; i++)
   {
     if (a[i] == b[i])
       return 1;
   }
   return 0;
}

/* { dg-final { scan-tree-dump {Analysis succeeded with vector mode [^\n]+ and HSSR} "vect" } } */
/* { dg-final { scan-tree-dump {add new stmt[^\n]*MASK_FF_HSSR_LOAD} "vect" } } */
