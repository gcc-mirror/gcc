/* PR tree-optimization/128404 */
/* { dg-do compile } */
/* { dg-require-effective-target vect_int } */

#define N 64

signed char a[N], b[N];
unsigned char r[N];

/* The average is done on unsigned short after narrowing.  A signed
   .AVG_FLOOR gets its top bit wrong, but only the low 8 bits are used.  */

void
f (void)
{
  for (int i = 0; i < N; i++)
    {
      unsigned int x = a[i];
      unsigned int y = b[i];
      r[i] = ((unsigned long long) x + y) >> 1;
    }
}

/* { dg-final { scan-tree-dump "vect_recog_average_pattern: detected" "vect" } } */
