/* { dg-do compile } */
/* { dg-options "-O1" } */

#include <arm_neon.h>

/* An unused conversion result must not leave a stale SSA name behind
   when the call is not folded.  */

void
test_vcvtq_s32_f32 (float32x4_t x)
{
  vcvtq_s32_f32 (x);
}
