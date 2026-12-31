/* PR target/130158 */
/* { dg-do run { target { *-*-linux* && lp64 } } } */
/* { dg-options "-Os -mabi=sysv -mno-avx -mtune=generic" } */

struct s { long b[6]; };
typedef long (__attribute__((ms_abi)) *fn_t) (long double, struct s,
					      unsigned char, float, int,
					      short, short);

__attribute__((ms_abi, noipa)) long
callee (long double x, struct s p, unsigned char u, float f, int i,
	short s, short t)
{
  return p.b[5];
}

fn_t volatile fn = callee;
long c, d;

/* Not noipa, since the bug needs -fipa-ra.  */
__attribute__((preserve_none, noinline)) char
foo (void)
{
  __asm__ volatile ("");
  return 0;
}

int
main (void)
{
  c = foo ();
  d = fn (0, (struct s) { 0 }, 0, 0, 0, 5, 0);
  fn (0, (struct s) { 0 }, 0, 0, 0, 0, 0);
  if (d != 0)
    __builtin_abort ();
  return 0;
}
