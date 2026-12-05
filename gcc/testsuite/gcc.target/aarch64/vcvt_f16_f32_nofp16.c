/* { dg-do compile } */
/* { dg-options "-O2" } */

#include <arm_neon.h>

#pragma GCC target "+nothing+simd"

float16x4_t
f1 (float32x4_t a)
{
  return vcvt_f16_f32 (a);
}

float16x8_t
f2 (float16x4_t r, float32x4_t a)
{
  return vcvt_high_f16_f32 (r, a);
}

float32x4_t
f3 (float16x4_t a)
{
  return vcvt_f32_f16 (a);
}

float32x4_t
f4 (float16x8_t a)
{
  return vcvt_high_f32_f16 (a);
}

/* { dg-final { scan-assembler-times {\tfcvtn\tv[0-9]+\.4h, v[0-9]+\.4s\n} 1 } } */
/* { dg-final { scan-assembler-times {\tfcvtn2\tv[0-9]+\.8h, v[0-9]+\.4s\n} 1 } } */
/* { dg-final { scan-assembler-times {\tfcvtl\tv[0-9]+\.4s, v[0-9]+\.4h\n} 1 } } */
/* { dg-final { scan-assembler-times {\tfcvtl2\tv[0-9]+\.4s, v[0-9]+\.8h\n} 1 } } */
