/* PR rtl-optimization/127550 */
/* { dg-do run } */
/* { dg-require-effective-target int32 } */

static volatile int V = 1;
int v, d;

int
main (void)
{
  int *p = V ? &v : &d;
  *p = -1;
  if ((unsigned) v >= ((unsigned long long) v & 0x1ffffffffULL))
    __builtin_abort ();
  return 0;
}

