/* { dg-do compile } */
/* { dg-options "-O3 -ffast-math -mcpu=olympus" } */

void
f (double *restrict p_new, double *restrict bvc, double *restrict e_old,
   double *restrict compression, double *restrict vnewc, double cls,
   double p_cut, double pmin, double eosvmax, int n)
{
  for (int i = 0; i < n; i++)
    bvc[i] = cls * (compression[i] + 1.0);
  for (int i = 0; i < n; i++)
    {
      p_new[i] = bvc[i] * e_old[i];
      if (__builtin_fabs (p_new[i]) < p_cut)
	p_new[i] = 0.0;
      if (vnewc[i] >= eosvmax)
	p_new[i] = 0.0;
      if (p_new[i] < pmin)
	p_new[i] = pmin;
    }
}

/* SVE compares issue at a lower rate than Advanced SIMD compares on Olympus,
   so Advanced SIMD is chosen at the Olympus vector length.  */
/* { dg-final { scan-assembler-not {\tfcm[a-z]+\tp[0-9]+\.d,} } } */
