/* PR target/125395 */
/* PR target/129804 */
/* { dg-do compile } */
/* { dg-options "-march=rv32gc_xtheadvector -mabi=ilp32d -O2" { target { rv32 } } } */
/* { dg-options "-march=rv64gc_xtheadvector -mabi=lp64d -O2" { target { rv64 } } } */

#include "riscv_vector.h"

/* The dynamic rounding instructions cannot implement these intrinsics.  */

vint32m1_t
test_vfcvt_rtz_x_f_v_i32m1 (vfloat32m1_t src, size_t vl)
{
  return __riscv_vfcvt_rtz_x_f_v_i32m1 (src, vl);
  /* { dg-error "requires the 'v' ISA extension" "" { target *-*-* } .-1 } */
}

vuint32m1_t
test_vfcvt_rtz_xu_f_v_u32m1 (vfloat32m1_t src, size_t vl)
{
  return __riscv_vfcvt_rtz_xu_f_v_u32m1 (src, vl);
  /* { dg-error "requires the 'v' ISA extension" "" { target *-*-* } .-1 } */
}

vint64m2_t
test_vfwcvt_rtz_x_f_v_i64m2 (vfloat32m1_t src, size_t vl)
{
  return __riscv_vfwcvt_rtz_x_f_v_i64m2 (src, vl);
  /* { dg-error "requires the 'v' ISA extension" "" { target *-*-* } .-1 } */
}

vuint64m2_t
test_vfwcvt_rtz_xu_f_v_u64m2 (vfloat32m1_t src, size_t vl)
{
  return __riscv_vfwcvt_rtz_xu_f_v_u64m2 (src, vl);
  /* { dg-error "requires the 'v' ISA extension" "" { target *-*-* } .-1 } */
}

vint32m1_t
test_vfncvt_rtz_x_f_w_i32m1 (vfloat64m2_t src, size_t vl)
{
  return __riscv_vfncvt_rtz_x_f_w_i32m1 (src, vl);
  /* { dg-error "requires the 'v' ISA extension" "" { target *-*-* } .-1 } */
}

vuint32m1_t
test_vfncvt_rtz_xu_f_w_u32m1 (vfloat64m2_t src, size_t vl)
{
  return __riscv_vfncvt_rtz_xu_f_w_u32m1 (src, vl);
  /* { dg-error "requires the 'v' ISA extension" "" { target *-*-* } .-1 } */
}

vfloat32m1_t
test_vfncvt_rod_f_f_w_f32m1 (vfloat64m2_t src, size_t vl)
{
  return __riscv_vfncvt_rod_f_f_w_f32m1 (src, vl);
  /* { dg-error "requires the 'v' ISA extension" "" { target *-*-* } .-1 } */
}
