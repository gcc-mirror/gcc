/* PR target/130157 */
/* { dg-do run { target { *-*-linux* && lp64 } } } */
/* { dg-options "-O0 -mabi=sysv" } */

typedef long (__attribute__((ms_abi)) *fn_t) (long, long);

__attribute__((ms_abi, noipa)) long
callee (long a, long b)
{
  return a * 10 + b;
}

fn_t volatile table[] = { callee };

__attribute__((ms_abi, noipa)) long
caller (long a, long b)
{
  __attribute__((musttail)) return table[0] (a + 1, b);
}

int
main (void)
{
  if (caller (1, 2) != 22)
    __builtin_abort ();
  return 0;
}
