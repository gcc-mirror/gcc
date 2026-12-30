/* PR tree-optimization/128404 */
/* { dg-do compile } */
/* { dg-require-effective-target vect_int } */

#define N 64

#ifndef SIGNEDNESS
#define SIGNEDNESS signed
#endif

SIGNEDNESS char a[N], b[N];
int r[N];

/* The widened average is right if the shift has the sign of the average.  */

void
f (void)
{
  for (int i = 0; i < N; i++)
    r[i] = (a[i] + b[i]) >> 1;
}

/* { dg-final { scan-tree-dump "vect_recog_average_pattern: detected" "vect" } } */
