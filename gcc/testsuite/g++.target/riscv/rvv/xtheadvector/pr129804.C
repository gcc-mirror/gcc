/* PR target/129804 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gc_xtheadvector -mabi=ilp32d" { target { rv32 } } } */
/* { dg-options "-O2 -march=rv64gc_xtheadvector -mabi=lp64d" { target { rv64 } } } */
/* { dg-additional-options "-mrvv-vector-bits=zvl -ffreestanding" } */

#include <riscv_vector.h>

typedef vfloat32m1_t f32x4 __attribute__ ((riscv_rvv_vector_bits (128)));
typedef vint32m1_t i32x4 __attribute__ ((riscv_rvv_vector_bits (128)));

i32x4
select_convert (i32x4 a, i32x4 b, f32x4 x, i32x4 old)
{
  return (a < b) ? __builtin_convertvector (x, i32x4) : old;
}

/* { dg-final { scan-assembler-not {vf[wn]?cvt\.(rtz\.)?xu?\.f\.} } } */
