/* { dg-do compile { target aarch64_asm_sve_ok } } */
/* { dg-options "-O3 -march=armv8-a+sve -mautovec-preference=sve-only --param vect-epilogues-nomask=0 -fdisable-rtl-cmpelim --param=vect-hssr-usage=0" } */

int
any_gt1 (int *restrict a, int *restrict b, int n)
{
  for (int i = 0; i < n; ++i)
    if (a[i] > b[i])
      return i;
  return 0;
}

/* { dg-prune-output "disable pass rtl-cmpelim" } */
/* { dg-final { scan-assembler-times {\tcmpgt\tp[0-9]+\.s, p[0-9]+/z, z[0-9]+\.s, z[0-9]+\.s} 2 } } */
