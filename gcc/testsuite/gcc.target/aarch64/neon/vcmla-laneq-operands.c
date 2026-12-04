/* The lane forms with a 128-bit indexed vector select a half of that vector,
   which needs it in a register: check that constants and memory operands are
   accepted too.  */
/* { dg-do compile } */
/* { dg-additional-options "-O0" } */

#include "arm_neon_test.h"

float32x4_t g_f32;
float16x8_t g_f16;

float32x2_t
test_mem_f32 (float32x2_t r, float32x2_t a, float32x4_t *p)
{
  return vcmla_laneq_f32 (r, a, *p, 1);
}

float32x2_t
test_global_f32 (float32x2_t r, float32x2_t a)
{
  return vcmla_rot90_laneq_f32 (r, a, g_f32, 1);
}

float32x2_t
test_constant_f32 (float32x2_t r, float32x2_t a)
{
  return vcmla_laneq_f32 (r, a, (float32x4_t) { 1, 2, 3, 4 }, 1);
}

float16x4_t
test_mem_f16 (float16x4_t r, float16x4_t a, float16x8_t *p)
{
  return vcmla_laneq_f16 (r, a, *p, 3);
}

float16x4_t
test_global_f16 (float16x4_t r, float16x4_t a)
{
  return vcmla_rot270_laneq_f16 (r, a, g_f16, 2);
}

float16x4_t
test_constant_f16 (float16x4_t r, float16x4_t a)
{
  return vcmla_laneq_f16 (r, a, vdupq_n_f16 (1.0f), 3);
}

/* { dg-final { scan-assembler-times {fcmla\t} 6 } } */
