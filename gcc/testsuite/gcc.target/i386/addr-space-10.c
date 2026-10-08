/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -fno-dse" } */

/* *P and *Q are different memory locations with the same address.  The
   stored values are also in generic memory locations.  A load from Q in
   another mode of the same size must not reuse those values.  */

typedef int v4si __attribute__ ((vector_size (16)));
typedef float v4sf __attribute__ ((vector_size (16)));

static const long long tabl[4] = { 1, 2, 3, 4 };
static const int tabi[4] = { 1, 2, 3, 4 };
static const v4si tabv[2] = { { 1, 2, 3, 4 }, { 5, 6, 7, 8 } };

double
f (int i, long long __seg_gs *p)
{
  double *q = (double *) (__UINTPTR_TYPE__) p;
  *p = tabl[i];
  return *q;
}

float
g (int i, int __seg_gs *p)
{
  float *q = (float *) (__UINTPTR_TYPE__) p;
  *p = tabi[i];
  return *q;
}

v4sf
h (int i, v4si __seg_gs *p)
{
  v4sf *q = (v4sf *) (__UINTPTR_TYPE__) p;
  *p = tabv[i];
  return *q;
}

/* { dg-final { scan-assembler-times {\t[a-z]+\t\(%[a-z0-9]+\), %} 3 } } */
