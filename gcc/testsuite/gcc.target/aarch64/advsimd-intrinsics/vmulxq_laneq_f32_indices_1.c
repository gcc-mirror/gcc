#include <arm_neon.h>

/* { dg-do compile } */
/* { dg-skip-if "" { *-*-* } { "-fno-fat-lto-objects" } } */
/* { dg-skip-if "" { arm*-*-* } } */

float32x4_t
f_vmulxq_laneq_f32 (float32x4_t v1, float32x4_t v2)
{
  float32x4_t res;
  /* { dg-error {passing -1 to argument 3 [^\n]*, which expects a value in the range \[0, 3\]} "" { target *-*-* } 0 } */
  res = vmulxq_laneq_f32 (v1, v2, -1);
  /* { dg-error {passing 4 to argument 3 [^\n]*, which expects a value in the range \[0, 3\]} "" { target *-*-* } 0 } */
  res = vmulxq_laneq_f32 (v1, v2, 4);
  return res;
}
