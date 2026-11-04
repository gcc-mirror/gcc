/* A zero arm that only becomes known after if-conversion should still
   fold the select into a single andnot.  */
/* { dg-do compile } */
/* { dg-options "-O2 -mavx2 -mfpmath=sse -mtune-ctrl=^sse_movcc_use_blendv" } */

void
foo (float *a, int n)
{
  for (int i = 0; i < n; i++)
    {
      float x = a[i];
      a[i] = (x > 0.0f) * (2 - x * x);
    }
}

/* { dg-final { scan-assembler-not "vorps" } } */
