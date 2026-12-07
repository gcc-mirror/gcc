/* { dg-do compile } */
/* { dg-additional-options "-O3" } */
/* { dg-additional-options "-mavx2" { target { i?86-*-* x86_64-*-* } } } */
/* { dg-additional-options "-march=armv8-a+sve" { target aarch64*-*-* } } */

/* d = a * (b * (2 - m)) with m conditionally loaded from a group of 3.  */
void f (float *restrict d, float *restrict a, float *restrict b, float *restrict m,
	float *restrict p, float *restrict c, float *restrict g, float *restrict e, long n)
{
  for (long i = 0; i < n; i++)
    {
      float mx, my, mz;
      if (c[i] > g[i])
	{ mx = m[3*i]; my = m[3*i+1]; mz = m[3*i+2]; }
      else
	{ mx = p[3*i]; my = p[3*i+1]; mz = p[3*i+2]; }
      float br = b[2*i] * (2.f - mx), bi = b[2*i+1] * (2.f - my);
      d[2*i] = a[2*i] * br - a[2*i+1] * bi;
      d[2*i+1] = a[2*i] * bi + a[2*i+1] * br;
      e[i] = mz;
    }
}
