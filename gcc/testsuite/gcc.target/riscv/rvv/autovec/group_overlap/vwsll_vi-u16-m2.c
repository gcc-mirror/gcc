/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

/* Use a constant vector in the vv intrinsic to exercise the vector-immediate
   constraint rather than the scalar pattern.  */
#define SHIFT_IMM(DATA, VL) \
  __riscv_vwsll_vv_u32m4 (DATA, (vuint16m2_t) {}, VL)

DEF_GROUP_OVERLAP_UNARY_0(
  __riscv_vsetvlmax_e16m2,
  vuint16m2_t,
  vuint32m4_t,
  __riscv_vle16_v_u16m2,
  SHIFT_IMM,
  __riscv_vse32_v_u32m4,
  vwsll_vi,
  LOOP_UNARY_BODY_X8)

/* { dg-final { scan-assembler {vwsll\.vi\s+(?:v0,v2|v4,v6|v8,v10|v12,v14|v16,v18|v20,v22|v24,v26|v28,v30),0\M} } } */
/* { dg-final { scan-assembler-not {vwsll\.vi\s+(v[0-9]+),\1,} } } */
