/* { dg-do compile } */
/* { dg-options "-O2 -march=z13 -mzvector" } */

vector double
ctd (vector long long s)
{
  return __builtin_s390_vec_ctd_s64 (s, 32); /* { dg-error "constant argument 2 for builtin '__builtin_s390_vec_ctd_s64' is out of range \\(0-31\\)" } */
}  /* { dg-warning "builtin '__builtin_s390_vec_ctd_s64' is deprecated" "" { target *-*-* } .-1 } */

vector long long
ctsl (vector double d)
{
  return __builtin_s390_vec_ctsl (d, 32); /* { dg-error "constant argument 2 for builtin '__builtin_s390_vec_ctsl' is out of range \\(0-31\\)" } */
}  /* { dg-warning "builtin '__builtin_s390_vec_ctsl' is deprecated" "" { target *-*-* } .-1 } */

vector unsigned long long
ctul (vector double d)
{
  return __builtin_s390_vec_ctul (d, 32); /* { dg-error "constant argument 2 for builtin '__builtin_s390_vec_ctul' is out of range \\(0-31\\)" } */
}  /* { dg-warning "builtin '__builtin_s390_vec_ctul' is deprecated" "" { target *-*-* } .-1 } */
