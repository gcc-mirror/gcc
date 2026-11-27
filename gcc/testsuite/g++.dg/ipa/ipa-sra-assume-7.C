/* Test redirecting an .ASSUME call from an IPA-SRA clone that dropped an
   unused sub-object argument of a split parameter.  */

/* { dg-do run } */
/* { dg-options "-O2" } */

struct In
{
  int u, v;
};

struct O
{
  int a;
  In in;
};

static bool
h (In, int k, int c)
{
  return k == 3 && c == 5;
}

[[gnu::noinline]] static int
f (O p, int k, int c)
{
  In q = p.in;
  [[assume (h (q, k, c))]];
  return p.a + k * 10 + c;
}

[[gnu::noinline]] int
g (int v, int k, int c)
{
  O p = { v, { v, v } };
  return f (p, k, c);
}

volatile int vk = 3, vc = 5;

int
main ()
{
  if (g (100, vk, vc) != 135)
    __builtin_abort ();
}
