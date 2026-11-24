/* PR middle-end/127099 */
/* { dg-do run { target bitint } } */
/* { dg-options "-std=c23 -O2" } */

typedef unsigned _BitInt(4) u4;
typedef unsigned _BitInt(5) u5;
typedef _BitInt(5) s5;

__attribute__((noipa)) unsigned int
lshift (unsigned int x)
{
  return (x << (u4) 15) << (u4) 15;
}

__attribute__((noipa)) unsigned int
lshift_sum_fits (unsigned int x)
{
  return (x << (u4) 15) << (u4) 8;
}

__attribute__((noipa)) unsigned int
lshift_sum_ge_prec (unsigned int x)
{
  return (x << (u5) 31) << (u5) 31;
}

__attribute__((noipa)) unsigned int
rshift (unsigned int x)
{
  return (x >> (u4) 15) >> (u4) 15;
}

__attribute__((noipa)) unsigned int
rshift_sum_ge_prec (unsigned int x)
{
  return (x >> (u5) 31) >> (u5) 31;
}

__attribute__((noipa)) int
srshift (int x)
{
  return (x >> (s5) 15) >> (s5) 15;
}

__attribute__((noipa)) int
srshift_sum_ge_prec (int x)
{
  return (x >> (u5) 31) >> (u5) 31;
}

int
main (void)
{
  volatile unsigned int x = 0x80000001u;
  volatile int y = -5;
  volatile int z = 5;
  if (lshift (x) != (x << 30))
    __builtin_abort ();
  if (lshift (1) != 0x40000000u)
    __builtin_abort ();
  if (lshift_sum_fits (x) != (x << 23))
    __builtin_abort ();
  if (lshift_sum_ge_prec (x) != 0)
    __builtin_abort ();
  if (rshift (x) != (x >> 30))
    __builtin_abort ();
  if (rshift_sum_ge_prec (x) != 0)
    __builtin_abort ();
  if (srshift (y) != -1 || srshift (z) != 0)
    __builtin_abort ();
  if (srshift_sum_ge_prec (y) != -1 || srshift_sum_ge_prec (z) != 0)
    __builtin_abort ();
  return 0;
}
