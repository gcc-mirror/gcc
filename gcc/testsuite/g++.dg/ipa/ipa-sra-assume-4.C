/* Test that redirecting an .ASSUME call whose arguments have been
   modified in an IPA-SRA clone uses the right arguments.  */

/* { dg-do compile } */
/* { dg-options "-O2" } */

struct S
{
  int x, z;
};

static bool
h (S, int k)
{
  return k > 0;
}

[[gnu::noinline]] static int
f (S s, int k)
{
  [[assume (h (s, k))]];
  return s.x + k;
}

int
g (int v, int k)
{
  S s = { v, v };
  return f (s, k);
}
