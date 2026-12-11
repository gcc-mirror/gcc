/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvfbfmin -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_UNARY_0(
  __riscv_vsetvlmax_e16m2,
  vbfloat16m2_t,
  vfloat32m4_t,
  __riscv_vle16_v_bf16m2,
  __riscv_vfwcvtbf16_f_f_v_f32m4,
  __riscv_vse32_v_f32m4,
  vfwcvtbf16_f,
  LOOP_UNARY_BODY_X8)

/* { dg-final { scan-assembler-times {vfwcvtbf16\.f\.f\.v\s+v0,v2([^0-9]|$)} 1 } } */
/* { dg-final { scan-assembler-times {vfwcvtbf16\.f\.f\.v\s+v4,v6([^0-9]|$)} 1 } } */
