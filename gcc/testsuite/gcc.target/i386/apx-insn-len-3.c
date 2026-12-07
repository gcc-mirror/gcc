/* PR target/129479 */
/* { dg-do assemble { target { apxf && { { ! ia32 } && { ! *-*-darwin* } } } } } */
/* { dg-require-effective-target tls } */
/* { dg-options "-O2 -mapxf" } */

/* Post-reload splitters must not create a memory operand that the split
   insns reject.  NDD memory alternatives are only enabled when optimizing
   for size, hence the cold functions.  */

#define COLD __attribute__ ((cold, noipa))

__thread __int128 t;
__thread int ia[100];
__thread long la[100];
extern void foo (long);

COLD __int128
add_dw_zext (unsigned long x)
{
  return t + x;
}

COLD __int128
sub_dw_zext (unsigned long x)
{
  return t - x;
}

COLD __int128
neg_dw (void)
{
  return -t;
}

COLD int
subv_dw (__int128 x, __int128 *r)
{
  return __builtin_sub_overflow (t, x, r);
}

COLD void
not_si (void)
{
  int x = ~ia[17];
  if (x < 0)
    foo (x);
}

COLD void
not_di (void)
{
  long x = ~la[17];
  if (x < 0)
    foo (x);
}

COLD void
not_si_zext (void)
{
  unsigned x = ~ia[17];
  if ((int) x < 0)
    foo ((unsigned long) x);
}

COLD void
not_si_idx (int i)
{
  int x = ~ia[i];
  if (x < 0)
    foo (x);
}
