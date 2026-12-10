/* { dg-do run } */
/* { dg-options "-O2 -fsignaling-nans" } */
/* { dg-require-effective-target fenv_exceptions } */

//#include <stdio.h>
#include <fenv.h>

__attribute__((noipa,noinline))
void test(double x, int i)
{
  feclearexcept(FE_ALL_EXCEPT);
  int r = __builtin_isnan(x);
  if (r != i) {
    //fprintf(stderr,"isnan(%lg) = %d != %d\n",x,r,i);
    __builtin_abort();
  }
  if (fetestexcept(FE_INVALID)) {
    //fprintf(stderr,"FE_INVALID %lg\n",x);
    __builtin_abort();
  }
}

__attribute__((noipa,noinline))
void testf(float x, int i)
{
  feclearexcept(FE_ALL_EXCEPT);
  int r = __builtin_isnanf(x);
  if (r != i) {
    //fprintf(stderr,"isnanf(%g) = %d != %d\n",x,r,i);
    __builtin_abort();
  }
  if (fetestexcept(FE_INVALID)) {
    //fprintf(stderr,"FE_INVALID %lgf\n",x);
    __builtin_abort();
  }
}

int main()
{
  test(__builtin_nans(""),1);
  test(-__builtin_nans(""),1);
  test(__builtin_nan(""),1);
  test(-__builtin_nan(""),1);
  test(__builtin_inf(),0);
  test(-__builtin_inf(),0);
  test(0.0,0);
  test(-0.0,0);
  test(1.0,0);
  test(-1.0,0);

  testf(__builtin_nansf(""),1);
  testf(-__builtin_nansf(""),1);
  testf(__builtin_nanf(""),1);
  testf(-__builtin_nanf(""),1);
  testf(__builtin_inff(),0);
  testf(-__builtin_inff(),0);
  testf(0.0f,0);
  testf(-0.0f,0);
  testf(1.0f,0);
  testf(-1.0f,0);

  return 0;
}

