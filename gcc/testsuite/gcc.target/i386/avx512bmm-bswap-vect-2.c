/* { dg-do compile } */
/* { dg-options "-O3 -mavx512bmm -mavx512vl -mprefer-vector-width=256 --param vect-partial-vector-usage=0 -fdump-tree-vect-details" } */
/* { dg-final { scan-tree-dump-times "optimized: loop vectorized using 32 byte vectors" 3 "vect" } } */
/* { dg-final { scan-tree-dump-times "vectorized 0 loops in function" 2 "vect" { target int128 } } } */
/* { dg-final { scan-tree-dump-times "scalar_type: __int128 unsigned" 4 "vect" { target int128 } } } */
/* { dg-final { scan-assembler-not "%zmm" } } */
/* { dg-final { scan-assembler-times "vpshufb\[^\n\r\]*%ymm" 3 } } */

#include "avx512bmm-bswap-vect-1.c"
