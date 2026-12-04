/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_BINARY_3(
  __riscv_vsetvlmax_e32m4,
  vuint32m4_t,
  vuint64m8_t,
  size_t,
  __riscv_vle32_v_u32m4,
  __riscv_vwsll_vx_u64m8,
  __riscv_vse64_v_u64m8,
  vwsll_vx,
  LOOP_DUAL_WIDEN_BINARY_VX_BODY_X4)

/* { dg-final { scan-assembler {vwsll\.vx\s+(?:v0,v4|v8,v12|v16,v20|v24,v28),} } } */
/* { dg-final { scan-assembler-not {vwsll\.vx\s+(v[0-9]+),\1,} } } */
