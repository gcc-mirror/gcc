/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_BINARY_1(
  __riscv_vsetvlmax_e16m4,
  vuint16m4_t,
  vuint32m8_t,
  __riscv_vle16_v_u16m4,
  __riscv_vwsll_vv_u32m8,
  __riscv_vse32_v_u32m8,
  vwsll_vv,
  LOOP_DUAL_WIDEN_BINARY_BODY_X4)

/* Either narrow source can occupy the high four registers of vd.  */
/* { dg-final { scan-assembler {vwsll\.vv\s+(?:v0,v4|v8,v12|v16,v20|v24,v28),v[0-9]+} } } */
/* { dg-final { scan-assembler {vwsll\.vv\s+(?:v0,v[0-9]+,v4|v8,v[0-9]+,v12|v16,v[0-9]+,v20|v24,v[0-9]+,v28)\M} } } */
/* { dg-final { scan-assembler-not {vwsll\.vv\s+(v[0-9]+),(?:\1,|v[0-9]+,\1\M)} } } */
