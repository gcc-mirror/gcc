/* { dg-additional-options "-fmath-errno" } */

#include <errno.h>
#include "analyzer-decls.h"

float
test_1 (int *flag, float x)
{
  float t;
  float f;

  if (*flag)
    t = 2.0f;

  f = __builtin_acosf (x);

  if (*flag)
    f *= t; /* { dg-bogus "uninitialized" } */

  return f;
}

double
test_2 (double x)
{
  errno = 0;
  double r = __builtin_sqrt (x);
  __analyzer_eval (errno == 0); /* { dg-warning "UNKNOWN" } */
  return r;
}

double
test_3 (double x)
{
  int s = 5;
  double r = __builtin_lgamma_r (x, &s);
  __analyzer_eval (s == 5); /* { dg-warning "UNKNOWN" } */
  return r;
}
