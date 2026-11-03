/* { dg-do compile } */
/* { dg-options "-march=rv32gcv_zvfhmin -mabi=ilp32d" { target { rv32 } } } */
/* { dg-options "-march=rv64gcv_zvfhmin -mabi=lp64d" { target { rv64 } } } */

#include <riscv_vector.h>

vfloat16m1_t
test_add (vfloat16m1_t a, vfloat16m1_t b, size_t vl)
{
  return __riscv_vfadd (a, b, vl); /* { dg-error "requires the zvfh ISA extension" } */
}

vfloat32m2_t
test_widen_add (vfloat16m1_t a, vfloat16m1_t b, size_t vl)
{
  return __riscv_vfwadd_vv_f32m2 (a, b, vl); /* { dg-error "requires the zvfh ISA extension" } */
}

vfloat16m1_t
test_narrow_convert (vint32m2_t a, size_t vl)
{
  return __riscv_vfncvt_f (a, vl); /* { dg-error "requires the zvfh ISA extension" } */
}
