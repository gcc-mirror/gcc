/* PR target/129803 */
/* { dg-do compile { target { rv32 } } } */
/* { dg-options "-O2 -march=rv32gc_xtheadvector -mabi=ilp32d" } */

#include "riscv_vector.h"

/*
** extract:
**   ...
**   th\.vext\.x\.v\t.*
**   ...
**   th\.vext\.x\.v\t.*
**   ...
*/
uint64_t
extract (vuint64m1_t v, size_t i)
{
  return __riscv_th_vext_x_v_u64m1_u64 (v, i);
}

/*
** high:
**   ...
**   th\.vsrl\.vx\t.*
**   ...
**   th\.vext\.x\.v\t.*
**   ...
*/
uint32_t
high (vuint64m1_t v, size_t i)
{
  return __riscv_th_vext_x_v_u64m1_u64 (v, i) >> 32;
}

/* { dg-final { scan-assembler-times {th\.vsrl\.vx} 2 } } */
/* { dg-final { check-function-bodies "**" "" } } */
