/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gc -mabi=ilp32 -mbig-endian" } */
/* { dg-skip-if "" { *-*-* } { "-flto" } } */
/* { dg-final { check-function-bodies "**" "" } } */

typedef unsigned int u32;
typedef unsigned long long u64;

union double_bits
{
  double value;
  u64 bits;
};

/* Under the integer calling convention, 2 * XLEN floating-point reals are
   passed in the same way as other 2 * XLEN scalars.  On RV32BE, the lower
   addressed high word is therefore in the higher-numbered GPR.  */

/*
** double_pair_low:
**	ret
*/
u32 __attribute__ ((noipa))
double_pair_low (double x)
{
  union double_bits b = { .value = x };
  return (u32) b.bits;
}

/*
** double_pair_high:
**	mv	a0,a1
**	ret
*/
u32 __attribute__ ((noipa))
double_pair_high (double x)
{
  union double_bits b = { .value = x };
  return (u32) (b.bits >> 32);
}
