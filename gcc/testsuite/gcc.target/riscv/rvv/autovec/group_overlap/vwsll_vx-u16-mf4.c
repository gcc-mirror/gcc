/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_BINARY_3(
  __riscv_vsetvlmax_e16mf4,
  vuint16mf4_t,
  vuint32mf2_t,
  size_t,
  __riscv_vle16_v_u16mf4,
  __riscv_vwsll_vx_u32mf2,
  __riscv_vse32_v_u32mf2,
  vwsll_vx,
  LOOP_DUAL_WIDEN_BINARY_VX_BODY_X16)

/* A fractional source must not overlap the widened destination.  */
/* { dg-final { scan-assembler {vwsll\.vx\s+v[0-9]+,v[0-9]+,} } } */
/* { dg-final { scan-assembler-not {vwsll\.vx\s+(v[0-9]+),\1,} } } */
