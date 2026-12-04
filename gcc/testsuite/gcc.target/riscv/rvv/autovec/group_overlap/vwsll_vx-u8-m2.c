/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_BINARY_3(
  __riscv_vsetvlmax_e8m2,
  vuint8m2_t,
  vuint16m4_t,
  size_t,
  __riscv_vle8_v_u8m2,
  __riscv_vwsll_vx_u16m4,
  __riscv_vse16_v_u16m4,
  vwsll_vx,
  LOOP_DUAL_WIDEN_BINARY_VX_BODY_X8)

/* { dg-final { scan-assembler {vwsll\.vx\s+(?:v0,v2|v4,v6|v8,v10|v12,v14|v16,v18|v20,v22|v24,v26|v28,v30),} } } */
/* { dg-final { scan-assembler-not {vwsll\.vx\s+(v[0-9]+),\1,} } } */
