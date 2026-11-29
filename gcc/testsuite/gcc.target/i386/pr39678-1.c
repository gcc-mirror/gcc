/* PR target/39678 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The imaginary part of val is in the second eightbyte together with g.
   Both eightbytes are classified the same way with and without the second
   class of the complex float member, so there is no ABI change and no
   note.  */

struct X
{
  char c;
  __complex__ float val;
  float g;
};

struct X
foo (float *p)
{
  struct X x;
  x.c = -3;
  __real x.val = p[0];
  __imag x.val = p[1];
  x.g = p[2];
  return x;
}

/* { dg-bogus "the ABI of passing" "" { target *-*-* } 0 } */
