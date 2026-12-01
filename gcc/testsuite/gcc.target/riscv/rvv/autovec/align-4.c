/* { dg-do compile } */
/* { dg-options "-march=rva23u64 -mabi=lp64d -O3 -mvector-strict-align -fdump-tree-vect-details" } */

#include <stdint-gcc.h>

typedef int32_t ua_int32_t __attribute__ ((aligned (1)));

void
f (ua_int32_t *__restrict dst, ua_int32_t *__restrict src, int n)
{
  for (int i = 0; i < n; i++)
    dst[i] = src[i] + 1;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
/* { dg-final { scan-tree-dump "vect_model_load_cost: aligned" "vect" } } */
/* { dg-final { scan-tree-dump "vect_model_store_cost: aligned" "vect" } } */
/* { dg-final { scan-tree-dump-not "unaligned supported by hardware" "vect" } } */
/* { dg-final { scan-tree-dump-not "unaligned_(load|store)" "vect" } } */
/* { dg-final { scan-assembler {\mvle32\.v} } } */
/* { dg-final { scan-assembler {\mvse32\.v} } } */
/* { dg-final { scan-assembler {\mandi\t[a-z0-9]+,[a-z0-9]+,3} } } */
/* { dg-final { scan-assembler {\mlbu} } } */
