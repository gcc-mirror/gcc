/* { dg-do compile } */
/* PR target/127933 */
/* { dg-options "-O2 -march=rv64gcv -mabi=lp64d -g -fcompare-debug -fdump-rtl-vsetvl" } */

#include "riscv_vector.h"

void
vadd (int *a, const int *b, const int *c, unsigned long n)
{
  unsigned long vl = __riscv_vsetvl_e32m1 (n);
  vint32m1_t vb = __riscv_vle32_v_i32m1 (b, vl);
  vint32m1_t vc = __riscv_vle32_v_i32m1 (c, vl);
  vint32m1_t result = __riscv_vadd_vv_i32m1 (vb, vc, vl);

  __riscv_vse32_v_i32m1 (a, result, vl);
}

/* { dg-final { scan-assembler "vsetvli\\tzero,.*e32,m1,ta,ma" } } */
/* { dg-final { scan-rtl-dump-times "var_location:DI vl \\(clobber \\(const_int 0" 1 "vsetvl" } } */
