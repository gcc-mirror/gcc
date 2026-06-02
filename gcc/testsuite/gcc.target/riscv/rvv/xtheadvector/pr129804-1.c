/* PR target/129804 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gc_xtheadvector -mabi=ilp32d" { target { rv32 } } } */
/* { dg-options "-O2 -march=rv64gc_xtheadvector -mabi=lp64d" { target { rv64 } } } */
/* { dg-additional-options "-mrvv-vector-bits=zvl -ffreestanding" } */

#include <riscv_vector.h>

typedef vfloat32m1_t f32x4 __attribute__ ((riscv_rvv_vector_bits (128)));
typedef vint32m1_t i32x4 __attribute__ ((riscv_rvv_vector_bits (128)));
typedef vfloat64m2_t f64x4 __attribute__ ((riscv_rvv_vector_bits (256)));
typedef vint64m2_t i64x4 __attribute__ ((riscv_rvv_vector_bits (256)));
typedef vuint32m1_t u32x4 __attribute__ ((riscv_rvv_vector_bits (128)));
typedef vuint64m2_t u64x4 __attribute__ ((riscv_rvv_vector_bits (256)));

/* These conversions truncate regardless of the current rounding mode.  */
#define CONVERT(NAME, FROM, TO) \
  TO NAME (FROM x) { return __builtin_convertvector (x, TO); }

CONVERT (to_int, f32x4, i32x4)
CONVERT (to_uint, f32x4, u32x4)
CONVERT (widen, f32x4, i64x4)
CONVERT (widen_unsigned, f32x4, u64x4)
CONVERT (narrow, f64x4, i32x4)
CONVERT (narrow_unsigned, f64x4, u32x4)

/* { dg-final { scan-assembler-not {vf[wn]?cvt\.(rtz\.)?xu?\.f\.} } } */
