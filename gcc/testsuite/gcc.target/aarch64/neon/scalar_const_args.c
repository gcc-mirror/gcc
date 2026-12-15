/* Integer constant arguments to scalar intrinsics.  */
/* { dg-do run } */
/* { dg-options "-O0" } */

#include <arm_neon.h>
#include <stdint.h>

#define CHECK(X, Y) do { if ((X) != (Y)) __builtin_abort (); } while (0)

int
main (void)
{
  int16x4_t h4 = { 1, 2, 3, 4 };
  int16x8_t h8 = { 1, 2, 3, 4, 5, 6, 7, 8 };
  int32x2_t s2 = { 1, 2 };
  int32x4_t s4 = { 1, 2, 3, 4 };

  CHECK (vcvts_f32_s32 (-5), -5.0f);
  CHECK (vcvts_f32_u32 (4000000000u), 4000000000.0f);
  CHECK (vcvtd_f64_s64 (-5), -5.0);
  CHECK (vcvtd_f64_u64 (0x8000000000000000ull), 0x1p63);
  CHECK (vcvts_n_f32_s32 (-8, 2), -2.0f);
  CHECK (vcvts_n_f32_u32 (0x80000000u, 31), 1.0f);
  CHECK (vcvtd_n_f64_s64 (-12, 2), -3.0);
  CHECK (vcvtd_n_f64_u64 (0x8000000000000000ull, 63), 1.0);
  CHECK (vcvtd_s64_f64 (-2.5), -2);
  CHECK (vcvtad_s64_f64 (2.5), 3);
  CHECK (vcvts_n_s32_f32 (1.5f, 1), 3);
  CHECK (vget_lane_f64 (vcvt_f64_s64 (vcreate_s64 (7)), 0), 7.0);
  CHECK (vget_lane_f64 (vcvt_n_f64_s64 (vcreate_s64 (6), 1), 0), 3.0);

  CHECK (vqdmullh_s16 (3, 4), 24);
  CHECK (vqdmullh_s16 (INT16_MIN, INT16_MIN), INT32_MAX);
  CHECK (vqdmulls_s32 (-3, 4), -24);
  CHECK (vqdmulls_s32 (INT32_MIN, INT32_MIN), INT64_MAX);
  CHECK (vqdmullh_lane_s16 (3, h4, 2), 18);
  CHECK (vqdmullh_laneq_s16 (3, h8, 7), 48);
  CHECK (vqdmulls_lane_s32 (5, s2, 1), 20);
  CHECK (vqdmulls_laneq_s32 (5, s4, 3), 40);

  CHECK (vqdmlalh_s16 (100, 3, 4), 124);
  CHECK (vqdmlalh_s16 (INT32_MAX, 1, 1), INT32_MAX);
  CHECK (vqdmlals_s32 (100, 3, 4), 124);
  CHECK (vqdmlalh_lane_s16 (100, 3, h4, 2), 118);
  CHECK (vqdmlalh_laneq_s16 (100, 3, h8, 7), 148);
  CHECK (vqdmlals_lane_s32 (100, 5, s2, 1), 120);
  CHECK (vqdmlals_laneq_s32 (100, 5, s4, 3), 140);

  CHECK (vqdmlslh_s16 (100, 3, 4), 76);
  CHECK (vqdmlslh_s16 (INT32_MIN, 1, 1), INT32_MIN);
  CHECK (vqdmlsls_s32 (100, 3, 4), 76);
  CHECK (vqdmlslh_lane_s16 (100, 3, h4, 2), 82);
  CHECK (vqdmlslh_laneq_s16 (100, 3, h8, 7), 52);
  CHECK (vqdmlsls_lane_s32 (100, 5, s2, 1), 80);
  CHECK (vqdmlsls_laneq_s32 (100, 5, s4, 3), 60);

  return 0;
}
