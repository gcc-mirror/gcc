/* { dg-add-options vect_hssr } */
/* { dg-do compile } */
/* { dg-additional-options "-fdump-tree-vect-details" } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_hssr } */

#include <stdint.h>

#define type uint16_t

 #include <stdint.h>
void
foo (uint16_t *const restrict dst1,
     uint8_t *const restrict src1,
     uint16_t *const restrict src2, unsigned int n)
{
  for (int i = 0; i < n && src1[2 * i] + src1[2 * i + 1] != 5; i++)
    {
      uint8_t v1 = src1[2 * i];
      uint8_t v1a = src1[2 * i + 1];
      uint16_t v2 = src2[i];
      dst1[i] = v1 + v1a + v2;
    }
}

/* This should not be vectorized with HSSR as we can't handle multiple lanes.  */
/* { dg-final { scan-tree-dump-not {Analysis succeeded with vector mode [^\n]+ and HSSR} "vect" } } */
/* { dg-final { scan-tree-dump-not {add new stmt[^\n]*MASK_FF_HSSR_LOAD} "vect" } } */
