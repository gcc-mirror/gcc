/* Scalar version of minmax-13.c, with a constant bound.  */
/* { dg-do compile } */
/* { dg-options "-O2 -mavx2 -mfpmath=sse -mtune-ctrl=^sse_movcc_use_blendv" } */

float
clamp01 (float x)
{
  float t = x > 0.0f ? x : 0.0f;
  return t > 1.0f ? 1.0f : t;
}

/* { dg-final { scan-assembler "vminss" } } */
/* { dg-final { scan-assembler-not "vandnps" } } */
/* { dg-final { scan-assembler-not "vcmpltss" } } */
