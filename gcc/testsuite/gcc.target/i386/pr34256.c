/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -fomit-frame-pointer -march=core2" } */

#include <mmintrin.h>

__m64 x;
__m64 y;

unsigned long long  foo(__m64 m) {
  return _mm_cvtm64_si64(_mm_add_pi32(x, y));
}

/* Darwin has no PIE codegen mode, 64b is always PIC and a non-weak, non-extern
   non-common variable defined in the TU is accessed directly, which means that
   there are only 3 movs (even if the build is pie-enabled).  */
/* { dg-final { scan-assembler-times "mov" 3 { target { { nonpic || pie_enabled } && { ! *-*-darwin* } } } } } */
/* { dg-final { scan-assembler-times "mov" 5 { target { { { ! nonpic } && { ! pie_enabled } } && { ! *-*-darwin* } } } } } */
/* { dg-final { scan-assembler-times "mov" 3 { target *-*-darwin* } } } */
