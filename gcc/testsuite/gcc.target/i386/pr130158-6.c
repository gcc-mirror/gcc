/* PR target/130158 */
/* { dg-do run { target { *-*-linux* && lp64 } } } */
/* { dg-options "-O2 -mabi=ms -msse2 -fcall-saved-rsi -fcall-saved-xmm3" } */

/* TAIL must not restore %rsi, which holds an argument of the sibcall,
   and SUM must not expect that SET_XMM3 saves %xmm3, since a function
   with the SysV ABI never saves SSE registers.  */

__attribute__((sysv_abi, noipa)) long
callee (long a, long b)
{
  return a * 10 + b;
}

__attribute__((sysv_abi, noipa)) long
tail (long a)
{
  return callee (a, 2);
}

__attribute__((sysv_abi, noipa)) void
set_xmm3 (void)
{
  __asm__ volatile ("pcmpeqd %%xmm3, %%xmm3" : : : "xmm3");
}

__attribute__((sysv_abi, noipa)) double
sum (double *p)
{
  double a = p[0], b = p[1];
  __asm__ volatile ("" : "+x" (a), "+x" (b));
  set_xmm3 ();
  return a + b;
}

double x[2] = { 1, 2 };

__attribute__((sysv_abi)) int
main (void)
{
  if (tail (1) != 12 || sum (x) != 3)
    __builtin_abort ();
  return 0;
}
