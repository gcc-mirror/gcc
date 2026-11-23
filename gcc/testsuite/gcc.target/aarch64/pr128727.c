/* PR target/128727 */
/* { dg-do run { target bitint } } */
/* { dg-options "-O2 -mnarrow-gp-writes" } */

#include <stdio.h>
static volatile int X = 511;
static volatile unsigned long long Y = 0;
static int f(int a) { return a > 255 ? a : 0; }
int main(void) {
  int g = X;
  unsigned long long m = (_BitInt(9))g ? (_BitInt(9))f(g) : 0;
  unsigned short v = m;
  printf("%llu\n", Y * 1003 + v);
}

/* { dg-output "^65535\r?\n" } */
