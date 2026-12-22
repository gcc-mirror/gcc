/* PR target/130016 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gc_xtheadvector -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -march=rv64gc_xtheadvector -mabi=lp64d" { target rv64 } } */

#include "riscv_vector.h"

void
arg (vint8mf2_t x) /* { dg-error {argument type 'vint8mf2_t' requires the V ISA extension} } */
{
}

vint8mf2_t
result (void) /* { dg-error {return type 'vint8mf2_t' requires the V ISA extension} } */
{
  __builtin_unreachable ();
}
