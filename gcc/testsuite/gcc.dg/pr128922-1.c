/* PR c/128922 */
/* { dg-do run } */
/* { dg-options "" } */
/* { dg-require-effective-target trampolines } */

static int
call (int (*fp) (void))
{
  return fp ();
}

int
f (void)
{
  int g (void) { return 1; }
  auto int g (void);
  static int (*p) (void) = g;
  return g () + call (g) + p ();
}

int
h (int x)
{
  auto int g (void);
  int g (void) { return x; }
  auto int g (void);
  return g () + call (g);
}

int
main (void)
{
  if (f () != 3 || h (2) != 4)
    __builtin_abort ();
  return 0;
}
