/* Test redirecting an .ASSUME call to an IPA-SRA clone of an assume body
   with more than 16 parameters.  */

/* { dg-do compile } */
/* { dg-options "-O2" } */

struct S
{
  int x, z;
};

static bool
h (S, int a0, int a1, int a2, int a3, int a4, int a5, int a6, int a7,
   int a8, int a9, int a10, int a11, int a12, int a13, int a14, int a15,
   int a16)
{
  return a0 > 0 && a1 > 1 && a2 > 2 && a3 > 3 && a4 > 4 && a5 > 5
	 && a6 > 6 && a7 > 7 && a8 > 8 && a9 > 9 && a10 > 10 && a11 > 11
	 && a12 > 12 && a13 > 13 && a14 > 14 && a15 > 15 && a16 > 16;
}

[[gnu::noinline]] static int
f (S s, int a0, int a1, int a2, int a3, int a4, int a5, int a6, int a7,
   int a8, int a9, int a10, int a11, int a12, int a13, int a14, int a15,
   int a16)
{
  [[assume (h (s, a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12,
	       a13, a14, a15, a16))]];
  return s.x + a0 + a16;
}

int
g (int v, int a0, int a1, int a2, int a3, int a4, int a5, int a6, int a7,
   int a8, int a9, int a10, int a11, int a12, int a13, int a14, int a15,
   int a16)
{
  S s = { v, v };
  return f (s, a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13,
	    a14, a15, a16);
}
