/* { dg-do compile } */
/* { dg-require-effective-target vect_complex_add_float } */
/* { dg-add-options arm_v8_3a_complex_neon } */
/* { dg-additional-options "-ffast-math" } */

/* (a[i] + k, a[i + 1] + q) * (br, bi) is a complex multiplication for any
   k and q.  */

void
f (float *restrict d, float *restrict a, float br, float bi, float k,
   float q, int n)
{
  for (int i = 0; i < n; i += 4)
    {
      d[i] = (a[i] + k) * br - (a[i + 1] + q) * bi;
      d[i + 1] = (a[i] + k) * bi + (a[i + 1] + q) * br;
      d[i + 2] = (a[i + 2] + k) * br - (a[i + 3] + q) * bi;
      d[i + 3] = (a[i + 2] + k) * bi + (a[i + 3] + q) * br;
    }
}

/* { dg-final { scan-tree-dump "Found COMPLEX_MUL" "vect" } } */
