/* { dg-do compile } */
/* { dg-require-effective-target rv64 } */
/* { dg-options "-march=rv64gc_zksed -mabi=lp64d -O0" } */

#include "riscv_crypto.h"

/* The !__OPTIMIZE__ fallback macros for __riscv_sm4ed and __riscv_sm4ks
   used to expand with a trailing semicolon, so using either intrinsic in
   an expression either failed to compile or, with unary-friendly
   operators, silently dropped the rest of the expression.  */

uint32_t
foo (uint32_t rs1, uint32_t rs2)
{
  return __riscv_sm4ed (rs1, rs2, 0) * 2;
}

uint32_t
bar (uint32_t rs1, uint32_t rs2)
{
  return (__riscv_sm4ks (rs1, rs2, 1) + 1) * 2;
}
