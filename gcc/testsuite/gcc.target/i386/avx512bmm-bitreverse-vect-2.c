/* { dg-do compile } */
/* { dg-options "-O3 -mavx512bmm -mavx512vl -mprefer-vector-width=256 --param vect-partial-vector-usage=0 -fdump-tree-vect-details" } */
/* { dg-final { scan-tree-dump-times "optimized: loop vectorized" 4 "vect" } } */
/* { dg-final { scan-assembler-not "%zmm" } } */
/* { dg-final { scan-assembler-times "vbitrevb\[^\n\r\]*%ymm" 4 } } */
/* { dg-final { scan-assembler-times "vpshufb\[^\n\r\]*%ymm" 3 } } */

#include "avx512bmm-bitreverse-vect-1.c"
