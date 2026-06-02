/* PR target/129804 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gc_xtheadvector -mabi=ilp32d" { target { rv32 } } } */
/* { dg-options "-O2 -march=rv64gc_xtheadvector -mabi=lp64d" { target { rv64 } } } */
/* { dg-additional-options "-mrvv-vector-bits=zvl -ffreestanding" } */
/* { dg-additional-options "-fno-trapping-math -fno-rounding-math -fno-signed-zeros" } */

#include <riscv_vector.h>

typedef vfloat32m1_t f32x4 __attribute__ ((riscv_rvv_vector_bits (128)));
typedef vint32m1_t i32x4 __attribute__ ((riscv_rvv_vector_bits (128)));

/* Folding the two conversions to trunc must not introduce vfcvt.rtz.  */
f32x4
round_to_zero (f32x4 x)
{
  return __builtin_convertvector (__builtin_convertvector (x, i32x4), f32x4);
}

/* { dg-final { scan-assembler-not {vf[wn]?cvt\.(rtz\.)?xu?\.f\.} } } */
