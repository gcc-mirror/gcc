/* { dg-do compile } */
/* { dg-options "-mavx10.3 -O2" } */
/* { dg-final { scan-assembler "vpinterleavehb\[ \\t\]+\[^\n\]*%ymm" } } */
/* { dg-final { scan-assembler "vpinterleavelb\[ \\t\]+\[^\n\]*%ymm" } } */
/* { dg-final { scan-assembler "vpinterleavehw\[ \\t\]+\[^\n\]*%ymm" } } */
/* { dg-final { scan-assembler "vpinterleavelw\[ \\t\]+\[^\n\]*%ymm" } } */
/* { dg-final { scan-assembler-not "vperm2i128" } } */

#define N 32

void
__attribute__((noinline))
foo_b (char *__restrict d, char *__restrict a, char *__restrict b)
{
  for (int i = 0; i < N; i++)
    {
      d[2 * i] = a[i];
      d[2 * i + 1] = b[i];
    }
}

void
__attribute__((noinline))
foo_w (short *__restrict d, short *__restrict a, short *__restrict b)
{
  for (int i = 0; i < N / 2; i++)
    {
      d[2 * i] = a[i];
      d[2 * i + 1] = b[i];
    }
}
