/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -maceopfp16" } */
/* { dg-final { scan-assembler-times "top2phps\[ \t]" 1 } } */
#include <immintrin.h>

__m512h a1,a2;

void op ()
{
  _tile_op2ph_ps (1, a1, a2);
}
