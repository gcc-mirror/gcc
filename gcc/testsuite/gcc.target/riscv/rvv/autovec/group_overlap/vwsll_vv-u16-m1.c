/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_BINARY_1(
  __riscv_vsetvlmax_e16m1,
  vuint16m1_t,
  vuint32m2_t,
  __riscv_vle16_v_u16m1,
  __riscv_vwsll_vv_u32m2,
  __riscv_vse32_v_u32m2,
  vwsll_vv,
  LOOP_DUAL_WIDEN_BINARY_BODY_X16)

/* { dg-final { scan-assembler {vwsll\.vv\s+(?:v0,v1|v2,v3|v4,v5|v6,v7|v8,v9|v10,v11|v12,v13|v14,v15|v16,v17|v18,v19|v20,v21|v22,v23|v24,v25|v26,v27|v28,v29|v30,v31),v[0-9]+\M} } } */
/* { dg-final { scan-assembler {vwsll\.vv\s+(?:v0,v[0-9]+,v1|v2,v[0-9]+,v3|v4,v[0-9]+,v5|v6,v[0-9]+,v7|v8,v[0-9]+,v9|v10,v[0-9]+,v11|v12,v[0-9]+,v13|v14,v[0-9]+,v15|v16,v[0-9]+,v17|v18,v[0-9]+,v19|v20,v[0-9]+,v21|v22,v[0-9]+,v23|v24,v[0-9]+,v25|v26,v[0-9]+,v27|v28,v[0-9]+,v29|v30,v[0-9]+,v31)\M} } } */
/* { dg-final { scan-assembler-not {vwsll\.vv\s+(v[0-9]+),(?:\1,|v[0-9]+,\1\M)} } } */
