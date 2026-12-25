/* PR target/129877 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gcv -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -march=rv64gcv -mabi=lp64d" { target rv64 } } */

#include "riscv_vector.h"

/* A valid mask parameter must not hide an unsupported data type.  */
void
mask_first (vbool16_t mask, vfloat16m1_t x) /* { dg-error {argument type 'vfloat16m1_t' requires the zvfhmin or zvfh ISA extension} } */
{}

__attribute__ ((target ("arch=+zvfhmin")))
void
with_zvfhmin (vbool16_t mask, vfloat16m1_t x)
{}
