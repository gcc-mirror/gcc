#include <arm_neon.h>

/* { dg-do compile } */
/* { dg-skip-if "" { *-*-* } { "-fno-fat-lto-objects" } } */
/* { dg-skip-if "" { arm*-*-* } } */

float64x1_t
f_vmulx_lane_f64 (float64x1_t v1, float64x1_t v2)
{
  float64x1_t res;
  /* { dg-error {passing -1 to argument 3 [^\n]*, which expects the value 0} "" { target *-*-* } 0 } */
  res = vmulx_lane_f64 (v1, v2, -1);
  /* { dg-error {passing 1 to argument 3 [^\n]*, which expects the value 0} "" { target *-*-* } 0 } */
  res = vmulx_lane_f64 (v1, v2, 1);
  return res;
}
