/* A select kept as UNSPEC_SSE_MOVCC must be costed as the and, andnot
   and or it is split into, so that if-conversion of several FP selects
   on one condition is not made more aggressive.  */
/* { dg-do compile } */
/* { dg-options "-O2 -msse2 -mno-sse4.1 -mfpmath=sse" } */

void
foo (float *r, float a, float b, float c, float d, float e, float f,
     float g)
{
  float x = e, y = f, z = g;
  if (a < b)
    {
      x = c;
      y = d;
      z = a;
    }
  r[0] = x;
  r[1] = y;
  r[2] = z;
}

/* { dg-final { scan-assembler-not "andnps" } } */
