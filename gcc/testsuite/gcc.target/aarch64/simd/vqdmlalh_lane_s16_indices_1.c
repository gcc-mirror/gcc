/* { dg-do assemble } */
/* { dg-options "-std=c99" } */
#include <arm_neon.h>

int
main (int argc, char **argv)
{
  uint64x1_t base_c = vcreate_u64 (0x9999aaaabbbbccccULL);
  int16_t int16_b = 0x5678;
  int16x4_t int16x4_c = vreinterpret_s16_u64 (base_c);
  int32_t int32_a = 0xdeadbeef;

  /* { dg-error {passing -1 to argument 4 [^\n]*, which expects a value in the range \[0, 3\]} "" {target *-*-*} 0 } */
  vqdmlalh_lane_s16 (int32_a, int16_b, int16x4_c, -1);
  /* { dg-error {passing 4 to argument 4 [^\n]*, which expects a value in the range \[0, 3\]} "" {target *-*-*} 0 } */
  vqdmlalh_lane_s16 (int32_a, int16_b, int16x4_c, 4);
}
