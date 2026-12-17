/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -macev2" } */
#include <immintrin.h>

__m512i a1,a2;

void ace ()
{
  _tile_op8fmxbf4_ps (2, a1, a2, 4); /* { dg-error "the last argument must not use reserved value immediate" "" { target { ! ia32 } } 0 } */
}
