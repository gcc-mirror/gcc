/* PR target/129857 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv64gcv -mabi=lp64d" } */

#include "riscv_vector.h"

vbool16_t
second_after_integer (vbool16_t a, int n, vbool16_t b)
{
  return b;
}

vbool16_t
second_after_float (vbool16_t a, double n, vbool16_t b)
{
  return b;
}

/* { dg-final { scan-assembler-times {vmv1r\.v\s+v0,v8} 2 } } */
