/* PR target/129479 */
/* { dg-do assemble { target { apxf && { { ! ia32 } && { ! *-*-darwin* } } } } } */
/* { dg-require-effective-target maybe_x32 } */
/* { dg-options "-O2 -mapxf -mx32 -maddress-mode=short" } */

/* EVEX insns with a memory operand and an imm32 must not exceed 15 bytes
   with an address size prefix.  */

#define COLD __attribute__ ((cold))

extern void foo (int);

int
ccmp (int *p, int i)
{
  return (p[i + 1000] == 100000) & (p[i + 2000] == 100000);
}

COLD int
add (int *p, int i)
{
  int x = p[i + 1000] + 100000;
  if (x == 0)
    foo (x);
  return x;
}

COLD int
sub (int *p, int i)
{
  int x = p[i + 1000] - 100000;
  if (x < 0)
    foo (x);
  return x;
}

COLD int
and (int *p, int i)
{
  int x = p[i + 1000] & 0x12345;
  if (x)
    foo (x);
  return x;
}

COLD int
addv (int *p, int i, int *r)
{
  return __builtin_add_overflow (p[i + 1000], 100000, r);
}
