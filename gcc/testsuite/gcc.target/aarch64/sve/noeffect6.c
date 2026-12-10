/* { dg-do compile } */
/* { dg-options "-O3 -march=armv8-a+sve --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable" } */
/* { dg-final { scan-assembler-times {\tld1h\tz[0-9]+\.h, p[0-9]+/z, \[x[0-9]+, x[0-9]+(, lsl 1)?\]} 2 } } */
/* { dg-final { scan-assembler {\tcmpgt\tp[0-9]+\.h, p[0-9]+/z, z[0-9]+\.h, z[0-9]+\.h} } } */
/* { dg-final { scan-assembler {\tb\.(any|none)\t\.L[0-9]+} } } */
/* { dg-final { scan-assembler {\tsplice\tz[0-9]+\.h, p[0-9]+, z[0-9]+\.h, z[0-9]+\.h} } } */

#define N 1000
short a[N] = {0};
short b[N] = {0};

__attribute__ ((noipa, noinline))
short foo (void)
{
  for (unsigned short i = 0; i < N; i++)
    {
      if (a[i] > b[i])
	return a[i];
    }
  return 0;
}
