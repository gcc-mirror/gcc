/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

/* Use a constant vector in the vv intrinsic to exercise the vector-immediate
   constraint rather than the scalar pattern.  */
#define SHIFT_IMM(DATA, VL) \
  __riscv_vwsll_vv_u16mf4 (DATA, (vuint8mf8_t) {}, VL)

DEF_GROUP_OVERLAP_UNARY_0(
  __riscv_vsetvlmax_e8mf8,
  vuint8mf8_t,
  vuint16mf4_t,
  __riscv_vle8_v_u8mf8,
  SHIFT_IMM,
  __riscv_vse16_v_u16mf4,
  vwsll_vi,
  LOOP_UNARY_BODY_X16)

/* A fractional source must not overlap the widened destination.  */
/* { dg-final { scan-assembler {vwsll\.vi\s+v[0-9]+,v[0-9]+,0\M} } } */
/* { dg-final { scan-assembler-not {vwsll\.vi\s+(v[0-9]+),\1,} } } */
