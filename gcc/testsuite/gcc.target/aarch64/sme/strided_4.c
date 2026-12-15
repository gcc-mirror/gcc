// { dg-options "-O2" }

#include <arm_sme.h>

#pragma GCC target "+sme2"

// PR target/129573
// A strided tuple that is live across a call must not be allocated to
// registers that the call clobbers.  EXT follows the SVE PCS, so it
// preserves z8-z23 only.

void ext (svfloat32_t) __arm_streaming __arm_inout("za");

void
test1 (float32_t *dest) __arm_streaming __arm_inout("za")
{
  svfloat32x4_t t0 = svread_hor_za32_f32_vg4 (0, 0);
  svfloat32x4_t t1 = svread_hor_za32_f32_vg4 (1, 0);
  svfloat32x4_t t2 = svread_hor_za32_f32_vg4 (2, 0);
  svfloat32x4_t t3 = svread_hor_za32_f32_vg4 (3, 0);
  svfloat32x4_t v = svcreate4 (svget4 (t0, 0), svget4 (t1, 0),
			       svget4 (t2, 0), svget4 (t3, 0));
  ext (svget4 (t0, 3));
  svst1 (svptrue_c32 (), dest, v);
}

// { dg-final { scan-assembler-not {\tst1w\t\{(?:z[0-9]+\.s, )*z(?:[0-7]|2[4-9]|3[01])\.s(?:, |\})} } }
