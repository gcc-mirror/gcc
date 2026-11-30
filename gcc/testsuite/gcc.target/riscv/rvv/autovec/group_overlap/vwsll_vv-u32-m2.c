/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_BINARY_1(
  __riscv_vsetvlmax_e32m2,
  vuint32m2_t,
  vuint64m4_t,
  __riscv_vle32_v_u32m2,
  __riscv_vwsll_vv_u64m4,
  __riscv_vse64_v_u64m4,
  vwsll_vv,
  LOOP_DUAL_WIDEN_BINARY_BODY_X4)

/* { dg-final { scan-assembler {vwsll\.vv\s+(?:v0,v2|v4,v6|v8,v10|v12,v14|v16,v18|v20,v22|v24,v26|v28,v30),v[0-9]+\M} } } */
/* { dg-final { scan-assembler {vwsll\.vv\s+(?:v0,v[0-9]+,v2|v4,v[0-9]+,v6|v8,v[0-9]+,v10|v12,v[0-9]+,v14|v16,v[0-9]+,v18|v20,v[0-9]+,v22|v24,v[0-9]+,v26|v28,v[0-9]+,v30)\M} } } */
/* { dg-final { scan-assembler-not {vwsll\.vv\s+(v[0-9]+),(?:\1,|v[0-9]+,\1\M)} } } */
