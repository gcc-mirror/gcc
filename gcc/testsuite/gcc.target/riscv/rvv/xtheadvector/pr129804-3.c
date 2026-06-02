/* PR target/129804 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gc_xtheadvector -mabi=ilp32d" { target { rv32 } } } */
/* { dg-options "-O2 -march=rv64gc_xtheadvector -mabi=lp64d" { target { rv64 } } } */
/* { dg-additional-options "-mrvv-vector-bits=zvl -ffreestanding" } */

#include <riscv_vector.h>

typedef vfloat64m4_t f64x8 __attribute__ ((riscv_rvv_vector_bits (512)));
typedef vfloat16m1_t f16x8 __attribute__ ((riscv_rvv_vector_bits (128)));

/* Narrowing through float requires round-to-odd in the first step.  */
f16x8
narrow (f64x8 x)
{
  return __builtin_convertvector (x, f16x8);
}

/* { dg-final { scan-assembler-not {vfncvt\.(rod\.)?f\.f\.} } } */
