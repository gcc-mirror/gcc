/* { dg-do compile } */
/* { dg-options "-O2 -march=z13 -mno-vx" } */

typedef unsigned char v16qi __attribute__ ((vector_size (16)));

v16qi
foo (v16qi a, v16qi b, v16qi c)
{
  return __builtin_s390_vperm (a, b, c); /* { dg-error "builtin '__builtin_s390_vperm' requires '-mvx'" } */
}
