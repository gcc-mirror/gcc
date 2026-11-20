/* { dg-do assemble } */
/* { dg-options "-std=c99" } */
#include <arm_neon.h>

int
main (int argc, char **argv)
{
  uint64x1_t base_a = vcreate_u64 (0x1111222233334444ULL);
  uint64x1_t base_b = vcreate_u64 (0x5555666677778888ULL);
  uint64x2_t baseq_a = vcombine_u64 (base_a, base_b);
  uint64x1_t base_c = vcreate_u64 (0x9999aaaabbbbccccULL);
  uint64x2_t baseq_b = vcombine_u64 (base_b, base_c);
  int32x4_t int32x4_a = vreinterpretq_s32_u64 (baseq_a);
  int32x4_t int32x4_b = vreinterpretq_s32_u64 (baseq_b);

  /* { dg-error {passing -1 to argument 3 [^\n]*, which expects a value in the range \[0, 3\]} "" {target *-*-*} 0 } */
  vqdmull_high_laneq_s32 (int32x4_a, int32x4_b, -1);
  /* { dg-error {passing 4 to argument 3 [^\n]*, which expects a value in the range \[0, 3\]} "" {target *-*-*} 0 } */
  vqdmull_high_laneq_s32 (int32x4_a, int32x4_b, 4);
}
