/* { dg-do compile } */
/* { dg-options "-O -fgimple -Wno-psabi" } */

typedef unsigned int v4si __attribute__ ((vector_size (16)));
typedef int v4ssi __attribute__ ((vector_size (16)));

void __GIMPLE (ssa)
f (v4si x)
{
  v4si _1;
  v4si _2;

  __BB(2):
  _1 = ~x_3(D);
  _2 = .POPCOUNT (_1);
  return;
}

void __GIMPLE (ssa)
g (v4ssi x)
{
  v4ssi _1;
  v4si _2;
  v4si _3;

  __BB(2):
  _1 = ~x_4(D);
  _2 = (v4si) _1;
  _3 = .POPCOUNT (_2);
  return;
}
