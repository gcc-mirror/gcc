/* { dg-do run { target { riscv_v && rv64 } } } */
/* { dg-require-effective-target riscv_v_ok } */
/* { dg-options "-march=rv64gcv -mabi=lp64d -O2 -ftree-vectorize --param=gpr2vr-cost=0" } */

/* The combine path of *widen_mul_plus_vx demands the vtype of the
   widened result, so the vsetvl pass used to emit e64 in front of
   vwmaccu.vx with 32-bit sources, which is an illegal instruction.
   The noinline keeps the vectorized loop in the callee.  */

#include <stdint.h>

volatile unsigned vn = 8;
volatile uint32_t vrs1 = 7;

__attribute__ ((noinline)) void
test_widen_macc (uint64_t *restrict vd, uint32_t *restrict vs2,
		 uint32_t rs1, unsigned n)
{
  unsigned int i;

  for (i = 0; i < n; i++)
    vd[i] = (uint64_t) vs2[i] * (uint64_t) rs1 + vd[i];
}

int
main (void)
{
  uint64_t vd[8];
  uint32_t vs2[8];
  unsigned int i;

  for (i = 0; i < 8; i++)
    {
      vs2[i] = 100 + i;
      vd[i] = 1000 + i;
    }

  test_widen_macc (vd, vs2, vrs1, vn);

  for (i = 0; i < 8; i++)
    if (vd[i] != (uint64_t) vs2[i] * vrs1 + 1000 + i)
      __builtin_abort ();

  return 0;
}
