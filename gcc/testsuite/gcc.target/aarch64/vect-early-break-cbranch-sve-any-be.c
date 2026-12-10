/* { dg-do compile } */
/* { dg-require-effective-target aarch64_mbig_endian } */
/* { dg-options "-O3 -mbig-endian -march=armv8.2-a+sve -mautovec-preference=asimd-only" } */

/* The Adv. SIMD mask cannot be viewed as an SVE predicate in big-endian
   mode.  Keep the Adv. SIMD comparison and reduce its mask with ADDHN.  */
#include "vect-early-break-cbranch-sve-any.c"

/* { dg-final { scan-assembler {\taddhn\t} } } */
