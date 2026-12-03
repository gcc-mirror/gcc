/* Verify we don't ICE on divide by NaN.  */
/* { dg-additional-options "-ffast-math" } */

double i;

void
foo()
{
  _Atomic double d = 18446744073709551615.;
  i /= d;
}
