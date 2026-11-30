/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_BINARY_1(
  __riscv_vsetvlmax_e8mf4,
  vuint8mf4_t,
  vuint16mf2_t,
  __riscv_vle8_v_u8mf4,
  __riscv_vwsll_vv_u16mf2,
  __riscv_vse16_v_u16mf2,
  vwsll_vv,
  LOOP_DUAL_WIDEN_BINARY_BODY_X16)

/* A fractional source must not overlap the widened destination.  */
/* { dg-final { scan-assembler {vwsll\.vv\s+v[0-9]+,v[0-9]+,v[0-9]+\M} } } */
/* { dg-final { scan-assembler-not {vwsll\.vv\s+(v[0-9]+),(?:\1,|v[0-9]+,\1\M)} } } */
