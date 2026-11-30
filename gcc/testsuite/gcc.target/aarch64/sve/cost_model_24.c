/* { dg-do compile } */
/* { dg-options "-O3 -ffast-math -mcpu=olympus" } */

void
f1 (long *restrict counts, int *restrict list, long n)
{
  for (long i = 0; i < n; i++)
    if (counts[i] != counts[i + 1])
      list[counts[i]] = i;
}

void
f2 (double *restrict x, long *restrict idx, int *restrict list, long n)
{
  for (long i = 0; i < n; i++)
    if (x[i] > 0.0)
      list[idx[i]] = i;
}

/* A compare that guards a scatter store does not make the loop too
   expensive for SVE.  */
/* { dg-final { scan-assembler-times {\tst1w\tz[0-9]+\.d, p[0-9]+, \[x[0-9]+, z[0-9]+\.d, lsl 2\]} 2 } } */
