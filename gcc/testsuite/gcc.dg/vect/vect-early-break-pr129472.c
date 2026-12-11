/* PR tree-optimization/129472 */
/* { dg-do compile } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_int } */
/* { dg-additional-options "-O3" } */

long idx, out;
int *ptr;

void
f (int size)
{
  while (size)
    {
      size = ptr[++idx];
      if (size & 200)
	out = 1;
    }
}
