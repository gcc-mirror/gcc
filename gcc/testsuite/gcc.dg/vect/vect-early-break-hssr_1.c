/* { dg-add-options vect_hssr } */
/* { dg-do compile } */
/* { dg-additional-options "-fdump-tree-vect-details" } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_hssr } */

#include <stdint.h>

#define type uint16_t

void foo(
        type * const restrict dst1,
        type * const restrict dst2,
        type * const restrict src1,
        type * const restrict src1b,
        type * const restrict src2,
        type * const restrict src3,
        unsigned int n)
{

    for (int i = 0; i < n; i++) {
        type v1 = src1[i];
        type v1b = src1b[i];
        if (v1 == v1b) {break;}
        type v2 = src2[i];
        dst1[i] = v1 + v2;
        if (v2 == 1) {break;}
        type v3 = src3[i];
        dst2[i] = v1 + v2 + v3;
    }
}

/* { dg-final { scan-tree-dump {Analysis succeeded with vector mode [^\n]+ and HSSR} "vect" } } */
// We need two hssr regions here so there should be 2 reads
/* { dg-final { scan-tree-dump-times {add new stmt for region[^\n]*READ_HSSR_STATE} 2 "vect" } } */
/* { dg-final { scan-tree-dump-times {add new stmt[^\n]*MASK_FF_HSSR_LOAD} 3 "vect" } } */
