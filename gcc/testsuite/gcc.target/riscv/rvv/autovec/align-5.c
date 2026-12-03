/* { dg-do compile } */
/* { dg-options "-march=rva23u64 -mabi=lp64d -O3 -mno-vector-strict-align -fdump-tree-vect-details" } */

#include <stdint-gcc.h>

void
f (uint8_t *__restrict dst, int dstride, uint8_t *__restrict src, int stride)
{
  for (int i = 0; i < 4; i++, dst += dstride, src += stride)
    {
      dst[0] = src[0] + 1;
      dst[1] = src[1] + 2;
      dst[2] = src[2] + 3;
      dst[3] = src[3] + 4;
    }
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
/* { dg-final { scan-tree-dump "1 times unaligned_load \\(misalign -1\\) costs 1 in body" "vect" } } */
/* { dg-final { scan-tree-dump "1 times unaligned_store \\(misalign -1\\) costs 1 in body" "vect" } } */
/* { dg-final { scan-tree-dump-not "1 times unaligned_load \\(misalign -1\\) costs 2 in body" "vect" } } */
/* { dg-final { scan-tree-dump-not "1 times unaligned_store \\(misalign -1\\) costs 2 in body" "vect" } } */
/* { dg-final { scan-assembler {\mvle8\.v} } } */
/* { dg-final { scan-assembler {\mvse8\.v} } } */
