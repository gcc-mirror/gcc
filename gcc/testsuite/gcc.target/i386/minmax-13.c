/* Selects between the operands of a comparison should become min/max
   even when blendv is not used for conditional moves.  */
/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize -mavx2 -mtune-ctrl=^sse_movcc_use_blendv" } */

void
clampf (float *restrict out, const float *restrict in, float lo, float hi,
	int n)
{
  for (int i = 0; i < n; i++)
    {
      float t = in[i] > lo ? in[i] : lo;
      out[i] = hi < t ? hi : t;
    }
}

void
clampd (double *restrict out, const double *restrict in, double lo,
	double hi, int n)
{
  for (int i = 0; i < n; i++)
    {
      double t = in[i] > lo ? in[i] : lo;
      out[i] = hi < t ? hi : t;
    }
}

/* { dg-final { scan-assembler "vmaxps" } } */
/* { dg-final { scan-assembler "vminps" } } */
/* { dg-final { scan-assembler "vmaxpd" } } */
/* { dg-final { scan-assembler "vminpd" } } */
/* { dg-final { scan-assembler-not "vandnp\[sd\]" } } */
/* { dg-final { scan-assembler-not "vblendvp\[sd\]" } } */
