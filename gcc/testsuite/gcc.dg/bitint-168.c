/* PR middle-end/127099 */
/* { dg-do run { target bitint } } */
/* { dg-options "-fgimple -std=c23 -O2" } */

typedef unsigned _BitInt(4) u4;

/* Rotate by a count whose type is too narrow to hold 32 - 1.  */
__GIMPLE unsigned int
rot1 (unsigned int x)
{
  u4 c;
  unsigned int r;
  c = _Literal (u4) 1;
  r = x __ROTATE_LEFT c;
  return r;
}

__GIMPLE unsigned int
rot15 (unsigned int x)
{
  u4 c;
  unsigned int r;
  c = _Literal (u4) 15;
  r = x __ROTATE_LEFT c;
  return r;
}

int
main (void)
{
  volatile unsigned int x = 0x80000003u;
  if (rot1 (x) != ((x << 1) | (x >> 31)))
    __builtin_abort ();
  if (rot15 (x) != ((x << 15) | (x >> 17)))
    __builtin_abort ();
  return 0;
}
