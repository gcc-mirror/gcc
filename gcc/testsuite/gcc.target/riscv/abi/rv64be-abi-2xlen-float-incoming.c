/* { dg-do compile } */
/* { dg-options "-O2 -march=rv64gc -mabi=lp64 -mbig-endian" } */
/* { dg-skip-if "" { *-*-* } { "-flto" } } */
/* { dg-final { check-function-bodies "**" "" } } */

typedef unsigned long long u64;
typedef unsigned __int128 u128;

union long_double_bits
{
  long double value;
  u128 bits;
};

/* Under the integer calling convention, 2 * XLEN floating-point reals are
   passed in the same way as other 2 * XLEN scalars.  On RV64BE, the lower
   addressed high doubleword of a long double is therefore in the
   higher-numbered GPR.  */

/*
** long_double_pair_low:
**	ret
*/
u64 __attribute__ ((noipa))
long_double_pair_low (long double x)
{
  union long_double_bits b = { .value = x };
  return (u64) b.bits;
}

/*
** long_double_pair_high:
**	mv	a0,a1
**	ret
*/
u64 __attribute__ ((noipa))
long_double_pair_high (long double x)
{
  union long_double_bits b = { .value = x };
  return (u64) (b.bits >> 64);
}
