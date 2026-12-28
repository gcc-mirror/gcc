/* PR target/130018 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gcv -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -march=rv64gcv -mabi=lp64d" { target rv64 } } */

#include "riscv_vector.h"

void
f (vbfloat16m1_t x) /* { dg-error {argument type 'vbfloat16m1_t' requires vector bfloat16 support} } */
{
}

/* FP16 support does not enable BF16.  */
__attribute__ ((target ("arch=+zvfhmin")))
vbfloat16m1_t
g (vfloat16m1_t x) /* { dg-error {return type 'vbfloat16m1_t' requires vector bfloat16 support} } */
{
  __builtin_unreachable ();
}

/* BF16 support does not enable FP16.  */
__attribute__ ((target ("arch=+zvfbfmin")))
vbfloat16m1_t
h (vfloat16m1_t x) /* { dg-error {argument type 'vfloat16m1_t' requires the zvfhmin or zvfh ISA extension} } */
{
  __builtin_unreachable ();
}
