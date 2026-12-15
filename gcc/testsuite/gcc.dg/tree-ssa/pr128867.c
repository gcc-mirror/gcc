/* PR tree-optimization/128867 */
/* { dg-do run } */
/* { dg-require-effective-target inf } */
/* { dg-options "-O1" } */
/* { dg-add-options ieee } */

/* For b = -Inf, b / b is a NAN, so b / b u== -c is true for any c and
   says nothing about c.  */

__attribute__((noipa)) double
f (double a, float b, double c, long long ib)
{
  double L = __builtin_isless ((double)__builtin_islessgreater ((double)b / (double)b, -c), (double)__builtin_isgreater (0.0, (double)__builtin_isinf_sign ((double)b)));
  double R = (a + (6.0e-5 + c));
  return L < R ? (double)(float)ib : 5.0;
}

int
main (void)
{
  if (f (0.0, -__builtin_inff (), __builtin_inf (), 9ll << 40) != 0x1.2p+43)
    __builtin_abort ();
  return 0;
}
