/* PR target/130158 */
/* { dg-do run { target { *-*-linux* && lp64 } } } */
/* { dg-options "-O2 -fomit-frame-pointer -mabi=sysv" } */

/* The calls change the global register, so the second assignment in
   TEST is needed.  */

register long g asm ("rbp");

__attribute__((ms_abi, noipa)) void
ms_inc (void)
{
  g++;
}

__attribute__((preserve_none, noipa)) void
none_inc (void)
{
  g++;
}

__attribute__((noipa)) long
get (void)
{
  return g;
}

#define TEST(NAME)			\
  __attribute__((noipa)) long		\
  test_##NAME (void)			\
  {					\
    g = 5;				\
    NAME ();				\
    g = 5;				\
    return get ();			\
  }

TEST (ms_inc)
TEST (none_inc)

int
main (void)
{
  long saved = g;
  long r1 = test_ms_inc ();
  long r2 = test_none_inc ();
  g = saved;
  if (r1 != 5 || r2 != 5)
    __builtin_abort ();
  return 0;
}
