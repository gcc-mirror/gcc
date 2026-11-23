/* { dg-do compile } */
/* { dg-options "-O2 -mnarrow-gp-writes -fdump-rtl-narrow_gp_writes" } */
/* { dg-final { scan-assembler-times {\tands\tw[0-9]+, w[0-9]+, w[0-9]+} 1 } } */
/* { dg-final { scan-rtl-dump-times "Successfully narrowed insn" 1 "narrow_gp_writes" } } */

unsigned long long
test_backedge (unsigned long long x)
{
  unsigned long long sum = 0;
  x &= 255;

  while (x)
    {
      sum += x;
      x &= x - 1;
    }

  return sum;
}
