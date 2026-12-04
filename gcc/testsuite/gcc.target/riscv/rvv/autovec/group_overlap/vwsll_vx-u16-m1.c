/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_BINARY_3(
  __riscv_vsetvlmax_e16m1,
  vuint16m1_t,
  vuint32m2_t,
  size_t,
  __riscv_vle16_v_u16m1,
  __riscv_vwsll_vx_u32m2,
  __riscv_vse32_v_u32m2,
  vwsll_vx,
  LOOP_DUAL_WIDEN_BINARY_VX_BODY_X16)

/* { dg-final { scan-assembler {vwsll\.vx\s+(?:v0,v1|v2,v3|v4,v5|v6,v7|v8,v9|v10,v11|v12,v13|v14,v15|v16,v17|v18,v19|v20,v21|v22,v23|v24,v25|v26,v27|v28,v29|v30,v31),} } } */
/* { dg-final { scan-assembler-not {vwsll\.vx\s+(v[0-9]+),\1,} } } */
