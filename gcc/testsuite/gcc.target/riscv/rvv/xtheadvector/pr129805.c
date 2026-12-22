/* PR target/129805 */
/* { dg-do compile } */
/* { dg-options "-march=rv32gc_xtheadvector -mabi=ilp32d -O2" { target { rv32 } } } */
/* { dg-options "-march=rv64gc_xtheadvector -mabi=lp64d -O2" { target { rv64 } } } */

#include "riscv_vector.h"

vbool16_t
compare (vint32m2_t x, vint32m2_t y, size_t vl)
{
  return __riscv_vmseq_vv_i32m2_b16 (x, y, vl);
}

vbool32_t
invert (vbool32_t mask, size_t vl)
{
  return __riscv_vmnot_m_b32 (mask, vl);
}
