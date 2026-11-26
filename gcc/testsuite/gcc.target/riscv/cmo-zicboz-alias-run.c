/* { dg-do run { target riscv_zicboz_64b_ok } } */
/* { dg-options "-O2 -mrvv-max-lmul=m1" } */

static unsigned char buf[256] __attribute__ ((aligned (64)));

__attribute__ ((noipa)) static int
clear_range (unsigned char *dst, const unsigned char *p)
{
  dst = __builtin_assume_aligned (dst, 64);
  int before = *p;
  __builtin_memset (dst, 0, 256);
  return before - *p;
}

__attribute__ ((noipa)) static int
clear_block (unsigned char *p)
{
  int before = p[31];
  __builtin_riscv_zicboz_cbo_zero (p + 7);
  return before - p[31];
}

int
main (void)
{
  buf[111] = 43;
  if (clear_range (buf, buf + 111) != 43)
    __builtin_abort ();
  buf[31] = 17;
  if (clear_block (buf) != 17)
    __builtin_abort ();
  return 0;
}
