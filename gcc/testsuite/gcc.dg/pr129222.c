/* PR rtl-optimization/129222 */
/* { dg-do compile } */
/* { dg-options "-O2" } */

long long
foo (long long b)
{
  return b < 0 ? 0 : 0x7fffffffffffffffLL;
}
