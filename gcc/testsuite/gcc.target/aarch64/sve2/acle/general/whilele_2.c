/* { dg-do compile { target { ! aarch64_asm_sve2p1_ok } } } */
/* { dg-do assemble { target { aarch64_asm_sve2p1_ok } } } */
/* { dg-options "-O2 -save-temps" } */

#include <arm_sve.h>

#pragma GCC target "+sve2p1"

/* A predicate-as-counter result must not be folded to an all-true
   svbool_t when the limit is the maximum of the type.  */

svcount_t
test1 (int64_t x)
{
  return svwhilele_c8_s64 (x, INT64_MAX, 2);
}

svcount_t
test2 (uint64_t x)
{
  return svwhilele_c16_u64 (x, UINT64_MAX, 4);
}

svcount_t
test3 (int64_t x)
{
  return svwhilele_c32_s64 (x, INT64_MAX, 2);
}

svcount_t
test4 (uint64_t x)
{
  return svwhilele_c64_u64 (x, UINT64_MAX, 4);
}

/* { dg-final { scan-assembler-times {\twhilele\t} 2 } } */
/* { dg-final { scan-assembler-times {\twhilels\t} 2 } } */
