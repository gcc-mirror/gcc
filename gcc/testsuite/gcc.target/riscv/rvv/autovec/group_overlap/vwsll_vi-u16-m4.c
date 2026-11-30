/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

/* Use a constant vector in the vv intrinsic to exercise the vector-immediate
   constraint rather than the scalar pattern.  */
#define SHIFT_IMM(DATA, VL) \
  __riscv_vwsll_vv_u32m8 (DATA, (vuint16m4_t) {}, VL)

DEF_GROUP_OVERLAP_UNARY_0(
  __riscv_vsetvlmax_e16m4,
  vuint16m4_t,
  vuint32m8_t,
  __riscv_vle16_v_u16m4,
  SHIFT_IMM,
  __riscv_vse32_v_u32m8,
  vwsll_vi,
  LOOP_UNARY_BODY_X4)

/* { dg-final { scan-assembler {vwsll\.vi\s+(?:v0,v4|v8,v12|v16,v20|v24,v28),0\M} } } */
/* { dg-final { scan-assembler-not {vwsll\.vi\s+(v[0-9]+),\1,} } } */
