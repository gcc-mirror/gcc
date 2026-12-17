/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -maceopfp32" } */
/* { dg-final { scan-assembler-times "top1ps\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%tmm1(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "top1ps\[ \\t\]+\{rn-sae\}\[^\{\n\]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%tmm2(?:\n|\[ \\t\]+#)" 1 } } */
#include <immintrin.h>

__m512 a1,a2;

void op ()
{
  _tile_op1ps (1, a1, a2);
  _tile_op1_round_ps (2, a1, a2, 8);
}
