/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvfbfmin -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_UNARY_0(
  __riscv_vsetvlmax_e16m4,
  vbfloat16m4_t,
  vfloat32m8_t,
  __riscv_vle16_v_bf16m4,
  __riscv_vfwcvtbf16_f_f_v_f32m8,
  __riscv_vse32_v_f32m8,
  vfwcvtbf16_f,
  LOOP_UNARY_BODY_X4)

/* { dg-final { scan-assembler-times {vfwcvtbf16\.f\.f\.v\s+v0,v4([^0-9]|$)} 1 } } */
/* { dg-final { scan-assembler-times {vfwcvtbf16\.f\.f\.v\s+v8,v12([^0-9]|$)} 1 } } */
