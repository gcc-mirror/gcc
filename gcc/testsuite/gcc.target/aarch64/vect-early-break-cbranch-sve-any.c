/* { dg-do compile } */
/* { dg-options "-O3 -march=armv8.2-a+sve --param aarch64-autovec-preference=asimd-only -fdump-tree-vect-details" } */

int
any_positive (const int *a)
{
  for (int i = 0; i < 640; ++i)
    if (a[i] > 0)
      return 1;
  return 0;
}

/* { dg-final { scan-tree-dump "loop vectorized using 16 byte vectors" "vect" } } */
/* { dg-final { scan-assembler {\tcmpgt\tp[0-9]+\.s, p[0-9]+/z, z[0-9]+\.s, #0} } } */
/* { dg-final { scan-assembler {\tb\.any\t} } } */
/* { dg-final { scan-assembler-not {\taddhn\t} } } */
