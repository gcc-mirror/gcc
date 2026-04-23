/* PR target/129806 */
/* { dg-do compile } */
/* { dg-options "-march=rv32gc_xtheadvector -mabi=ilp32d -O2" { target { rv32 } } } */
/* { dg-options "-march=rv64gc_xtheadvector -mabi=lp64d -O2" { target { rv64 } } } */

#include "riscv_vector.h"

/* Tying the masked-off value to the execution mask must not make
   the masked comparison write v0 when LMUL is greater than one.  */
void
clip (int *out, vint32m2_t a, vint32m2_t b, size_t vl)
{
  vbool16_t m = __riscv_vmslt_vv_i32m2_b16 (a, b, vl);
  m = __riscv_vmslt_vx_i32m2_b16_mu (m, m, b, 3, vl);
  __riscv_vse32_v_i32m2_m (m, out, a, vl);
}

void
clip_float (float *out, vfloat32m2_t a, vfloat32m2_t b, size_t vl)
{
  vbool16_t m = __riscv_vmflt_vv_f32m2_b16 (a, b, vl);
  m = __riscv_vmflt_vf_f32m2_b16_mu (m, m, b, 0.0f, vl);
  __riscv_vse32_v_f32m2_m (m, out, a, vl);
}

/* { dg-final { scan-assembler-times {(?n)th\.vm[fs]\w+\.\w+\s+v[1-9][0-9]*,.*v0\.t} 2 } } */
