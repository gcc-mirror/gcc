/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -maceopfp64" } */
/* { dg-final { scan-assembler-times "top1pd\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%tmm1(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "top1pd\[ \\t\]+\{rn-sae\}\[^\{\n\]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%tmm2(?:\n|\[ \\t\]+#)" 1 } } */
#include <immintrin.h>

__m512d a1,a2,a3;

void op ()
{
  _tile_op1pd (1, a1, a2, a3);
  _tile_op1_round_pd (2, a1, a2, a3, 8);
}
