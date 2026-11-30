/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

/* Use a constant vector in the vv intrinsic to exercise the vector-immediate
   constraint rather than the scalar pattern.  */
#define SHIFT_IMM(DATA, VL) \
  __riscv_vwsll_vv_u64m2 (DATA, (vuint32m1_t) {}, VL)

DEF_GROUP_OVERLAP_UNARY_0(
  __riscv_vsetvlmax_e32m1,
  vuint32m1_t,
  vuint64m2_t,
  __riscv_vle32_v_u32m1,
  SHIFT_IMM,
  __riscv_vse64_v_u64m2,
  vwsll_vi,
  LOOP_UNARY_BODY_X16)

/* { dg-final { scan-assembler {vwsll\.vi\s+(?:v0,v1|v2,v3|v4,v5|v6,v7|v8,v9|v10,v11|v12,v13|v14,v15|v16,v17|v18,v19|v20,v21|v22,v23|v24,v25|v26,v27|v28,v29|v30,v31),0\M} } } */
/* { dg-final { scan-assembler-not {vwsll\.vi\s+(v[0-9]+),\1,} } } */
