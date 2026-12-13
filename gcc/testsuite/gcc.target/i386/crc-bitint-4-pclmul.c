/* PR tree-optimization/129388 */
/* { dg-do run { target { bitint && pclmul_runtime } } } */
/* { dg-do compile { target { bitint && { ! pclmul_runtime } } } } */
/* { dg-options "-mpclmul -O2 -std=c23 -fdump-tree-crc-details -fdump-rtl-dfinish" } */

#include "../../gcc.dg/torture/crc-bitint-4.c"

/* { dg-final { scan-tree-dump-times "calculates CRC!" 4 "crc" } } */
/* { dg-final { scan-rtl-dump "pclmulqdq" "dfinish" } } */
