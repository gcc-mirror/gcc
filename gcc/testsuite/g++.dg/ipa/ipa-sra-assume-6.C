/* Test that redirecting an .ASSUME call in an IPA-CP and IPA-SRA clone
   passes the right arguments to the assume body.  */

/* { dg-do run } */
/* { dg-options "-O2" } */

struct S
{
  int x, y, z;
};

static bool
h (S s, int u, S t, int k)
{
  return s.z > 0 && t.z > u && k > 0;
}

[[gnu::noinline]] static int
f (S s, int u, S t, int k)
{
  [[assume (h (s, u, t, k))]];
  return (s.x > 0) + (t.y > u) * 2 + (k > 0) * 4;
}

[[gnu::noinline]] int
g (int x, int y, int z, int k)
{
  S s = { x, y, z };
  S t = { x, y, z + 7 };
  return f (s, 7, t, k) + f (s, 7, t, k + 1);
}

int
main ()
{
  if (g (-1, 0, 1, 1) != 8)
    __builtin_abort ();
}
