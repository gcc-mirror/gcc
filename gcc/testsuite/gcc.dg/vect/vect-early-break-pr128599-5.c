/* PR tree-optimization/128599 */
/* { dg-do compile } */
/* { dg-add-options vect_early_break } */

/* The real and imaginary loads form a group with a nonconstant step.  */
long
find (_Complex float *p, long n, long stride, _Complex float value)
{
  for (long i = 0; i < n; ++i, p += stride)
    if (*p == value)
      return i;

  return n;
}
