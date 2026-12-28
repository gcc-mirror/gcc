/* PR target/129880 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gcv -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -march=rv64gcv -mabi=lp64d" { target rv64 } } */

#include "riscv_vector.h"

typedef vfloat16m1_t H;
typedef vfloat16m1_t half_float16;

void f (H x) {} /* { dg-error {argument type 'H'[^\n]* requires the zvfhmin or zvfh ISA extension} } */

/* The alias contains the element width but hides the element kind.  */
void g (half_float16 x) {} /* { dg-error {argument type 'half_float16'[^\n]* requires the zvfhmin or zvfh ISA extension} } */
