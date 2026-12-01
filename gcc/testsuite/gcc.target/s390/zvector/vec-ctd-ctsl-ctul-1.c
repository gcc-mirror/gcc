/* { dg-do compile } */
/* { dg-options "-O2 -march=z13 -mzvector" } */
/* { dg-final { scan-assembler-times "vcdgb\t" 3 } } */
/* { dg-final { scan-assembler-times "vcdlgb\t" 3 } } */
/* { dg-final { scan-assembler-times "vcgdb\t" 3 } } */
/* { dg-final { scan-assembler-times "vclgdb\t" 3 } } */

/* The scale factor of vec_ctd, vec_ctsl and vec_ctul ranges from 0 to 31.  */

vector double
ctd_s_0 (vector signed long long s)
{
  return __builtin_s390_vec_ctd (s, 0); /* { dg-warning "builtin '__builtin_s390_vec_ctd(_s64)?' is deprecated" } */
}

vector double
ctd_s_15 (vector signed long long s)
{
  return __builtin_s390_vec_ctd (s, 15); /* { dg-warning "builtin '__builtin_s390_vec_ctd(_s64)?' is deprecated" } */
}

vector double
ctd_s_31 (vector signed long long s)
{
  return __builtin_s390_vec_ctd (s, 31); /* { dg-warning "builtin '__builtin_s390_vec_ctd(_s64)?' is deprecated" } */
}

vector double
ctd_u_0 (vector unsigned long long u)
{
  return __builtin_s390_vec_ctd (u, 0); /* { dg-warning "builtin '__builtin_s390_vec_ctd(_u64)?' is deprecated" } */
}

vector double
ctd_u_15 (vector unsigned long long u)
{
  return __builtin_s390_vec_ctd (u, 15); /* { dg-warning "builtin '__builtin_s390_vec_ctd(_u64)?' is deprecated" } */
}

vector double
ctd_u_31 (vector unsigned long long u)
{
  return __builtin_s390_vec_ctd (u, 31); /* { dg-warning "builtin '__builtin_s390_vec_ctd(_u64)?' is deprecated" } */
}

vector signed long long
ctsl_0 (vector double d)
{
  return __builtin_s390_vec_ctsl (d, 0); /* { dg-warning "builtin '__builtin_s390_vec_ctsl' is deprecated" } */
}

vector signed long long
ctsl_15 (vector double d)
{
  return __builtin_s390_vec_ctsl (d, 15); /* { dg-warning "builtin '__builtin_s390_vec_ctsl' is deprecated" } */
}

vector signed long long
ctsl_31 (vector double d)
{
  return __builtin_s390_vec_ctsl (d, 31); /* { dg-warning "builtin '__builtin_s390_vec_ctsl' is deprecated" } */
}

vector unsigned long long
ctul_0 (vector double d)
{
  return __builtin_s390_vec_ctul (d, 0); /* { dg-warning "builtin '__builtin_s390_vec_ctul' is deprecated" } */
}

vector unsigned long long
ctul_15 (vector double d)
{
  return __builtin_s390_vec_ctul (d, 15); /* { dg-warning "builtin '__builtin_s390_vec_ctul' is deprecated" } */
}

vector unsigned long long
ctul_31 (vector double d)
{
  return __builtin_s390_vec_ctul (d, 31); /* { dg-warning "builtin '__builtin_s390_vec_ctul' is deprecated" } */
}
