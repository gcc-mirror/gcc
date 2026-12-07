/* { dg-require-effective-target arm_v8_3a_complex_neon_hw { target { aarch64*-*-* arm*-*-* } } } */
/* { dg-add-options arm_v8_3a_complex_neon } */
/* { dg-additional-options "-ffast-math" } */

/* b[0] is read again after the store through p, which can change it, so
   the second operands {br, bi} and {bi2, br2} are not a complex value and
   its swapped lanes.  */

#include "../tree-vect.h"

__attribute__((noipa)) void
f (float *restrict d, float *restrict a, _Complex float *b, float *p)
{
  float br = __real__ b[0], bi = __imag__ b[0];
  *p = 7;
  float bi2 = __imag__ b[0], br2 = __real__ b[0];
  d[0] = a[0] * br - a[1] * bi2;
  d[1] = a[0] * bi + a[1] * br2;
}

int
main (void)
{
  float a[2] = { 2, 3 }, d[2];
  _Complex float b[1];
  check_vect ();
  __real__ b[0] = 5;
  __imag__ b[0] = 11;
  f (d, a, b, (float *) b);
  if (d[0] != -23 || d[1] != 43)
    __builtin_abort ();
  __real__ b[0] = 5;
  __imag__ b[0] = 11;
  f (d, a, b, (float *) b + 1);
  if (d[0] != -11 || d[1] != 37)
    __builtin_abort ();
  return 0;
}
