/* PR target/129803 */
/* { dg-do compile } */
/* { dg-options "-march=rv32gc_xtheadvector -mabi=ilp32d -O2" { target { rv32 } } } */
/* { dg-options "-march=rv64gc_xtheadvector -mabi=lp64d -O2" { target { rv64 } } } */

#include "riscv_vector.h"

int8_t
extract (vint8m1_t v, size_t i)
{
  return __riscv_th_vext_x_v_i8m1_i8 (v, i);
}

/* { dg-final { scan-assembler {\mth\.vext\.x\.v\M} } } */
