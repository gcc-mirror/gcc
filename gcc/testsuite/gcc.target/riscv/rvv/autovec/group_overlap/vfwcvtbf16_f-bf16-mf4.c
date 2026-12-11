/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvfbfmin -mabi=lp64d" } */

#include "group_overlap.h"

DEF_GROUP_OVERLAP_UNARY_0(
  __riscv_vsetvlmax_e16mf4,
  vbfloat16mf4_t,
  vfloat32mf2_t,
  __riscv_vle16_v_bf16mf4,
  __riscv_vfwcvtbf16_f_f_v_f32mf2,
  __riscv_vse32_v_f32mf2,
  vfwcvtbf16_f,
  LOOP_UNARY_BODY_X16)

/* { dg-final { scan-assembler-not {vfwcvtbf16\.f\.f\.v\s+v([0-9]+),v\1([^0-9]|$)} } } */
