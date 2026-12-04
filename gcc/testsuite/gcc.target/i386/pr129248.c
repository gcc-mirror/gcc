/* PR tree-optimization/129248 */
/* { dg-do run } */
/* { dg-options "-O2 -msse4.1" } */
/* { dg-require-effective-target sse4 } */

#ifndef CHECK_H
#define CHECK_H "sse4_1-check.h"
#endif

#ifndef TEST
#define TEST sse4_1_test
#endif

#include CHECK_H

typedef unsigned char U __attribute__((vector_size (16)));
typedef signed char S __attribute__((vector_size (16)));

__attribute__((noipa)) void
f (U a, int *out)
{
  out[0] = a[0];
  out[1] = ((S) a)[1];
}

__attribute__((noipa)) void
g (U a, int *out)
{
  out[0] = ((S) a)[0];
  out[1] = a[1];
}

__attribute__((noipa)) void
h (U a, U b, int *out)
{
  out[0] = a[0];
  out[1] = ((S) b)[1];
}

static void
TEST (void)
{
  U a = { 200, 200 };
  U b = { 200, 200 };
  int out[2];

  f (a, out);
  if (out[0] != 200 || out[1] != -56)
    abort ();
  g (a, out);
  if (out[0] != -56 || out[1] != 200)
    abort ();
  h (a, b, out);
  if (out[0] != 200 || out[1] != -56)
    abort ();
}
