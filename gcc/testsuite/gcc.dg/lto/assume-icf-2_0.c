/* PR ipa/109112 */
/* With -fno-ipa-cp, IPA-ICF turned one of two identical assume bodies into
   a wrapper of the other, and the wrapper was emitted, so the link failed.  */
/* { dg-lto-do run } */
/* { dg-lto-options { { -O2 -flto -fno-ipa-cp } } } */

static inline int h (long x) { return x >= 3 && x <= 5; }

int g (long x) { return x * 3; }

long
f1 (long x)
{
  __attribute__((assume (h (x))));
  return g (x) + (x > 10 ? 1 : x == 3 ? 2 : 3);
}

long
f2 (long x)
{
  __attribute__((assume (h (x))));
  return g (x) + (x > 10 ? 1 : x == 3 ? 2 : 3);
}

long (*volatile p1) (long) = f1;
long (*volatile p2) (long) = f2;

int
main (void)
{
  if (p1 (4) != 15 || p2 (3) != 11)
    __builtin_abort ();
  return 0;
}
