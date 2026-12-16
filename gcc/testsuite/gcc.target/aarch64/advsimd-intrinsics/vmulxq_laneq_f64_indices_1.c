#include <arm_neon.h>

/* { dg-do compile } */
/* { dg-skip-if "" { *-*-* } { "-fno-fat-lto-objects" } } */
/* { dg-skip-if "" { arm*-*-* } } */

float64x2_t
f_vmulxq_laneq_f64 (float64x2_t v1, float64x2_t v2)
{
  float64x2_t res;
  /* { dg-error {passing -1 to argument 3 [^\n]*, which expects a value in the range \[0, 1\]} "" { target *-*-* } 0 } */
  res = vmulxq_laneq_f64 (v1, v2, -1);
  /* { dg-error {passing 2 to argument 3 [^\n]*, which expects a value in the range \[0, 1\]} "" { target *-*-* } 0 } */
  res = vmulxq_laneq_f64 (v1, v2, 2);
  return res;
}
