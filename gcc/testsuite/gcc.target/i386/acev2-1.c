/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -macev2" } */
/* { dg-final { scan-assembler-times "top4mxbsups\[ \t]" 1 } } */
/* { dg-final { scan-assembler-times "top4mxbusps\[ \t]" 1 } } */
/* { dg-final { scan-assembler-times "top4mxbuups\[ \t]" 1 } } */
/* { dg-final { scan-assembler-times "top8fmxbf4ps\[ \t]" 1 } } */
/* { dg-final { scan-assembler-times "top8fmxnssps\[ \t]" 1 } } */
/* { dg-final { scan-assembler-times "top8fmxnsups\[ \t]" 1 } } */
/* { dg-final { scan-assembler-times "top8fmxnusps\[ \t]" 1 } } */
/* { dg-final { scan-assembler-times "top8fmxnuups\[ \t]" 1 } } */
#include <immintrin.h>

__m512i a1,a2;

void op ()
{
  _tile_op4mxbsu_ps (2, a1, a2, 4);
  _tile_op4mxbus_ps (2, a1, a2, 4);
  _tile_op4mxbuu_ps (2, a1, a2, 4);
  _tile_op8fmxbf4_ps (2, a1, a2, 1);
  _tile_op8fmxnss_ps (2, a1, a2, 1);
  _tile_op8fmxnsu_ps (2, a1, a2, 1);
  _tile_op8fmxnus_ps (2, a1, a2, 1);
  _tile_op8fmxnuu_ps (2, a1, a2, 1);
}
