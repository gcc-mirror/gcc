/* { dg-do compile } */
/* { dg-options "-O3 -march=armv8-a" } */
/* { dg-final { scan-assembler {\tcmp\tw[0-9]+, w[0-9]+} } } */
/* { dg-final { scan-assembler {\tmov\tw0, 1} } } */
/* { dg-final { scan-assembler {\tmov\tw0, 0} } } */

#define N 1000
int a[N] = {0};
int b[N] = {0};

__attribute__ ((noipa, noinline))
int foo (void)
{
  for (int i = 0; i < (N / 2); i += 2)
    {
      if (a[i] > b[i])
	return 1;

      if (a[i + 1] > b[i + 1])
	return 1;
    }
  return 0;
}
