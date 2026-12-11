/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-require-effective-target fenv_exceptions } */
/* { dg-options "-O3 -ftrapping-math -fno-vect-cost-model -march=armv8.2-a+sve -msve-vector-bits=scalable --param=aarch64-autovec-preference=sve-only --param=vect-bb-prefer-partial-vectors=1" } */

#include <fenv.h>

__attribute__((noipa)) void
divide3 (float *out, float a, float b, float c, float d)
{
  out[0] = a / d;
  out[1] = b / d;
  out[2] = c / d;
}

int
main (void)
{
  float out[3];

  if (feclearexcept (FE_ALL_EXCEPT))
    return 2;

  divide3 (out, 6, 8, 10, 2);

  if (fetestexcept (FE_INVALID))
    return 1;

  return out[0] != 3 || out[1] != 4 || out[2] != 5;
}
