/* { dg-do run { target riscv_zbb_zbs_ok } } */
/* { dg-additional-options "-std=c99" } */

/* If bclr drops the sign extension, this loop never terminates.  */

extern void abort (void);

__attribute__((noipa, target("arch=+zbb,+zbs"))) unsigned
bit_walk (unsigned x)
{
  unsigned r = 0;
  unsigned guard = 0;

  for (unsigned m = x; m; m &= m - 1)
    {
      if (++guard > 32)
	abort ();
      r += (unsigned) __builtin_ctz (m);
    }
  return r;
}

int
main (void)
{
  if (bit_walk (0x80000001u) != 31)
    abort ();
  return 0;
}
