/* PR target/130157 */
/* { dg-do run { target { *-*-linux* && lp64 } } } */
/* { dg-options "-O2 -mabi=sysv -mcall-ms2sysv-xlogues -fcall-used-rsi" } */

/* The out-of-line restore stub uses %rsi as its base pointer and
   restores it, so %rsi must not hold the address of the sibcall.  */

typedef long (__attribute__((ms_abi)) *fn_t) (long, long);

__attribute__((noipa)) void
sysv_fn (void)
{
}

__attribute__((ms_abi, noipa)) long
callee (long a, long b)
{
  return a * 10 + b;
}

__attribute__((ms_abi, noipa)) long
caller (fn_t fn, long a, long b)
{
  /* The call to a SYSV function enables the out-of-line stubs.  */
  sysv_fn ();
  /* Steer the address of the sibcall to %rsi.  */
  __asm__ ("" : "+S" (fn));
  return fn (a + 1, b);
}

int
main (void)
{
  if (caller (callee, 1, 2) != 22)
    __builtin_abort ();
  return 0;
}
