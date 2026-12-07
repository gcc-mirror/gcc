/* { dg-do compile } */
/* { dg-require-effective-target vect_complex_add_float } */
/* { dg-add-options arm_v8_3a_complex_neon } */
/* { dg-additional-options "-ffast-math" } */

/* The real part of a is a[i] + k in lane 0 but a[i] + p in lane 1, so this
   is not a complex multiplication unless p == k.  */

void
f (float *restrict d, float *restrict a, float br, float bi, float k,
   float p, int n)
{
  for (int i = 0; i < n; i += 4)
    {
      d[i] = (a[i] + k) * br - (a[i + 1] + k) * bi;
      d[i + 1] = (a[i] + p) * bi + (a[i + 1] + k) * br;
      d[i + 2] = (a[i + 2] + k) * br - (a[i + 3] + k) * bi;
      d[i + 3] = (a[i + 2] + p) * bi + (a[i + 3] + k) * br;
    }
}

/* { dg-final { scan-tree-dump-not "Found COMPLEX_MUL" "vect" } } */
