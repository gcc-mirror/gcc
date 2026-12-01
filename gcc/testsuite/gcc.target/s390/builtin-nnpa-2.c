/* { dg-do compile } */
/* { dg-options "-O2 -march=z15" } */

/* Verify that NNPA builtins diagnose an error when built for a target
   without the NNPA facility instead of ICEing.  */

typedef unsigned short v8hi __attribute__ ((vector_size (16)));
typedef float v4sf __attribute__ ((vector_size (16)));

v4sf
foo1 (v8hi x)
{
  return __builtin_s390_vclfnhs (x, 0); /* { dg-error "builtin '__builtin_s390_vclfnhs' requires NNPA facility" } */
}

v4sf
foo2 (v8hi x)
{
  return __builtin_s390_vclfnls (x, 0); /* { dg-error "builtin '__builtin_s390_vclfnls' requires NNPA facility" } */
}

v8hi
foo3 (v4sf x, v4sf y)
{
  return __builtin_s390_vcrnfs (x, y, 0); /* { dg-error "builtin '__builtin_s390_vcrnfs' requires NNPA facility" } */
}

v8hi
foo4 (v8hi x)
{
  return __builtin_s390_vcfn (x, 0); /* { dg-error "builtin '__builtin_s390_vcfn' requires NNPA facility" } */
}

v8hi
foo5 (v8hi x)
{
  return __builtin_s390_vcnf (x, 0); /* { dg-error "builtin '__builtin_s390_vcnf' requires NNPA facility" } */
}
