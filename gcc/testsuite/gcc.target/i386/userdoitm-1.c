/* { dg-do compile } */
/* { dg-options "-muserdoitm -O2"  } */
/* { dg-final { scan-assembler-times "rddoitm\[ \\t\]" 2  { target { ! ia32 } } } } */
/* { dg-final { scan-assembler-times "rddoitm\[ \\t\]" 1  { target { ia32 } } } } */
/* { dg-final { scan-assembler-times "wrdoitm\[ \\t\]" 2  { target { ! ia32 } } } } */
/* { dg-final { scan-assembler-times "wrdoitm\[ \\t\]" 1  { target { ia32 } } } } */
/* { dg-final { scan-assembler-times "setdoitm" 1  }  } */

#include <x86gprintrin.h>

volatile unsigned long long x1, x2;
volatile unsigned int y, y2;

void extern
userdoitm_test (void)
{
#ifdef __x86_64__
  _writedoitm_u64 (x1);
  x2 = _readdoitm_u64 ();
#endif
  _writedoitm_u32 (y);
  y2 = _readdoitm_u32 ();
  _setdoitm ();
}
