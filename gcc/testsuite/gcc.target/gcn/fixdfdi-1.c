/* Conversions from double to (unsigned) long are expanded inline.  */

/* { dg-do compile } */
/* { dg-options "-O2" } */

unsigned long
fu (double x)
{
  return (unsigned long) x;
}

long
fs (double x)
{
  return (long) x;
}

double
tr (double x)
{
  return __builtin_trunc (x);
}

/* { dg-final { scan-assembler-not "__fixunsdfdi" } } */
/* { dg-final { scan-assembler-not "__fixdfdi" } } */
/* { dg-final { scan-assembler-not "\\mtrunc\\M" } } */
/* { dg-final { scan-assembler-times "v_trunc_f64" 3 } } */
/* { dg-final { scan-assembler-times "v_ldexp_f64" 4 } } */
/* { dg-final { scan-assembler-times "v_floor_f64" 2 } } */
/* { dg-final { scan-assembler-times "v_cvt_u32_f64" 3 } } */
/* { dg-final { scan-assembler-times "v_cvt_i32_f64" 1 } } */
