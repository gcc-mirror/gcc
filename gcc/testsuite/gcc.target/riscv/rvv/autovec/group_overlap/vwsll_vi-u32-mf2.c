/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

/* Use a constant vector in the vv intrinsic to exercise the vector-immediate
   constraint rather than the scalar pattern.  */
#define SHIFT_IMM(DATA, VL) \
  __riscv_vwsll_vv_u64m1 (DATA, (vuint32mf2_t) {}, VL)

DEF_GROUP_OVERLAP_UNARY_0(
  __riscv_vsetvlmax_e32mf2,
  vuint32mf2_t,
  vuint64m1_t,
  __riscv_vle32_v_u32mf2,
  SHIFT_IMM,
  __riscv_vse64_v_u64m1,
  vwsll_vi,
  LOOP_UNARY_BODY_X16)

/* A fractional source must not overlap the widened destination.  */
/* { dg-final { scan-assembler {vwsll\.vi\s+v[0-9]+,v[0-9]+,0\M} } } */
/* { dg-final { scan-assembler-not {vwsll\.vi\s+(v[0-9]+),\1,} } } */
