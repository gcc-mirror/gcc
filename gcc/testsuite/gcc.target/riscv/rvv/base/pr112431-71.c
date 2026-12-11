/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvfbfmin -mabi=lp64d -O3" } */

#include <riscv_vector.h>

/* Widen the upper half of the merge operand from bf16 to fp32.  */
#define CONVERT(I)							\
  vfloat32m8_t d##I = __riscv_vle32_v_f32m8 (in + (I) * vl, vl);	\
  vbfloat16m4_t s##I = __riscv_vreinterpret_v_u16m4_bf16m4		\
    (__riscv_vreinterpret_v_u32m4_u16m4					\
      (__riscv_vreinterpret_v_f32m4_u32m4				\
	(__riscv_vget_v_f32m8_f32m4 (d##I, 1))));			\
  d##I = __riscv_vfwcvtbf16_f_f_v_f32m8_tu (d##I, s##I, 4);		\
  asm volatile ("" ::: "memory")

void
test_vfwcvtbf16 (const float *in, float *out)
{
  size_t vl = __riscv_vsetvlmax_e32m8 ();
  CONVERT (0);
  CONVERT (1);
  CONVERT (2);
  vfloat32m8_t d3 = __riscv_vle32_v_f32m8 (in + 3 * vl, vl);
  __riscv_vse32_v_f32m8 (out, d0, vl);
  __riscv_vse32_v_f32m8 (out + vl, d1, vl);
  __riscv_vse32_v_f32m8 (out + 2 * vl, d2, vl);
  __riscv_vse32_v_f32m8 (out + 3 * vl, d3, vl);
}

/* { dg-final { scan-assembler-times {vfwcvtbf16\.f\.f\.v\s+(?:v0,v4|v8,v12|v16,v20|v24,v28)\M} 3 } } */
/* { dg-final { scan-assembler-not {vmv[124]r\.v|csrr} } } */
