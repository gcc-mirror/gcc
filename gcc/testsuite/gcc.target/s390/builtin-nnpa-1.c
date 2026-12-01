/* { dg-do compile } */
/* { dg-options "-O2 -march=z16 -mno-vx" } */

/* Verify that NNPA builtins diagnose an error when built with -mno-vx
   instead of ICEing during expansion.  */

typedef unsigned short v8hi __attribute__ ((vector_size (16)));
typedef float v4sf __attribute__ ((vector_size (16)));
typedef unsigned int v4si __attribute__ ((vector_size (16)));

v4sf
foo1 (v8hi x)
{
  return __builtin_s390_vclfnhs (x, 0); /* { dg-error "builtin '__builtin_s390_vclfnhs' requires '-mvx'" } */
}

v4sf
foo2 (v8hi x)
{
  return __builtin_s390_vclfnls (x, 0); /* { dg-error "builtin '__builtin_s390_vclfnls' requires '-mvx'" } */
}

v8hi
foo3 (v4sf x, v4sf y)
{
  return __builtin_s390_vcrnfs (x, y, 0); /* { dg-error "builtin '__builtin_s390_vcrnfs' requires '-mvx'" } */
}

v8hi
foo4 (v8hi x)
{
  return __builtin_s390_vcfn (x, 0); /* { dg-error "builtin '__builtin_s390_vcfn' requires '-mvx'" } */
}

v8hi
foo5 (v8hi x)
{
  return __builtin_s390_vcnf (x, 0); /* { dg-error "builtin '__builtin_s390_vcnf' requires '-mvx'" } */
}
