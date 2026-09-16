/* { dg-add-options vect_hssr } */
/* { dg-do compile } */
/* { dg-additional-options "-fdump-tree-vect-details --save-temps" } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_hssr } */

#include <stdint.h>

#define type uint16_t

void
foo (uint16_t *const restrict dst1,
     uint16_t *const restrict src1,
     uint16_t *const restrict src2,
     unsigned int n)
{
  for (int i = 0; i < n; i++)
    {
      uint16_t v1 = src1[i];
      uint16_t v2 = src1[i] == 0 ? 0 : src2[i];
      if (v1 + v2 == 100) break;
      dst1[i] = v1 + v2;
    }
}

/* This should not be vectorized with HSSR as can not mask HSSR reads.  */
/* { dg-final { scan-tree-dump-not {Analysis succeeded with vector mode [^\n]+ and HSSR} "vect" } } */
/* { dg-final { scan-tree-dump-not {add new stmt[^\n]*MASK_FF_HSSR_LOAD} "vect" } } */
