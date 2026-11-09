/* { dg-do compile } */
/* { dg-options "-O2 -march=armv9-a+sme2" } */

typedef unsigned int u32;

/* Without +ssve-bitperm streaming code cannot use BEXT or BDEP.  */

u32
compress32 (u32 x, u32 m) [[arm::streaming]]
{
  return __builtin_bitcompressg (x, m);
}

u32
expand32 (u32 x, u32 m) [[arm::streaming]]
{
  return __builtin_bitexpandg (x, m);
}

/* { dg-final { scan-assembler-not {\tbext\t} } } */
/* { dg-final { scan-assembler-not {\tbdep\t} } } */
