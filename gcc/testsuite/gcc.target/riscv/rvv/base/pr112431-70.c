/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d -O3" } */

#include <riscv_vector.h>

/* Shift the upper half of the merge operand by a run-time count.  */
#define SHIFT(I)							\
  vuint32m8_t d##I = __riscv_vle32_v_u32m8 (in + (I) * vl, vl);		\
  vuint16m4_t s##I = __riscv_vreinterpret_v_u32m4_u16m4		\
    (__riscv_vget_v_u32m8_u32m4 (d##I, 1));				\
  d##I = __riscv_vwsll_vx_u32m8_tu (d##I, s##I, count, 4);		\
  asm volatile ("" ::: "memory")

void
test_vx (const uint32_t *in, uint32_t *out, size_t count)
{
  size_t vl = __riscv_vsetvlmax_e32m8 ();
  SHIFT (0);
  SHIFT (1);
  SHIFT (2);
  vuint32m8_t d3 = __riscv_vle32_v_u32m8 (in + 3 * vl, vl);
  __riscv_vse32_v_u32m8 (out, d0, vl);
  __riscv_vse32_v_u32m8 (out + vl, d1, vl);
  __riscv_vse32_v_u32m8 (out + 2 * vl, d2, vl);
  __riscv_vse32_v_u32m8 (out + 3 * vl, d3, vl);
}

/* { dg-final { scan-assembler-times {vwsll\.vx\s+(?:v0,v4|v8,v12|v16,v20|v24,v28),} 3 } } */
/* { dg-final { scan-assembler-not {vmv[124]r\.v|csrr} } } */
