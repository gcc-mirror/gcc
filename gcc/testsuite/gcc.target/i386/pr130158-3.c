/* PR target/130158 */
/* { dg-do run { target { *-*-linux* && lp64 } } } */
/* { dg-options "-O2 -mabi=ms -msse2" } */

/* A function without SSE can't save the SSE registers, so with -fipa-ra
   its callers must not keep values in them.  */

static __attribute__((sysv_abi, noinline)) void
set_sse (void)
{
  __asm__ volatile ("pcmpeqd %%xmm6, %%xmm6\n\t"
		    "pcmpeqd %%xmm7, %%xmm7\n\t"
		    "pcmpeqd %%xmm8, %%xmm8\n\t"
		    "pcmpeqd %%xmm9, %%xmm9\n\t"
		    "pcmpeqd %%xmm10, %%xmm10\n\t"
		    "pcmpeqd %%xmm11, %%xmm11\n\t"
		    "pcmpeqd %%xmm12, %%xmm12\n\t"
		    "pcmpeqd %%xmm13, %%xmm13\n\t"
		    "pcmpeqd %%xmm14, %%xmm14\n\t"
		    "pcmpeqd %%xmm15, %%xmm15"
		    : : : "xmm6", "xmm7", "xmm8", "xmm9", "xmm10",
		    "xmm11", "xmm12", "xmm13", "xmm14", "xmm15");
}

__attribute__((noipa)) double
get (int i)
{
  return i;
}

#define TEST(ATTR)						\
  static __attribute__((ATTR, noinline,				\
			target ("no-sse,fpmath=387"))) void	\
  ATTR##_fn (void)						\
  {								\
    set_sse ();							\
    __asm__ volatile ("");					\
  }								\
								\
  __attribute__((noipa)) double					\
  test_##ATTR (void)						\
  {								\
    double a = get (1);						\
    double b = get (2);						\
    ATTR##_fn ();						\
    return a + b;						\
  }

TEST (sysv_abi)
TEST (no_callee_saved_registers)

__attribute__((sysv_abi)) int
main (void)
{
  if (test_sysv_abi () != 3 || test_no_callee_saved_registers () != 3)
    __builtin_abort ();
  return 0;
}
