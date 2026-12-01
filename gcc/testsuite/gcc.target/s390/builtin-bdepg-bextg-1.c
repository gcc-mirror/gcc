/* { dg-do compile } */
/* { dg-options "-O2 -march=z16" } */

/* Verify that z17 builtins diagnose an error instead of ICEing.  */

unsigned long
foo1 (unsigned long a, unsigned long b)
{
  return __builtin_s390_bdepg (a, b); /* { dg-error "builtin '__builtin_s390_bdepg' requires z17 or higher" } */
}

unsigned long
foo2 (unsigned long a, unsigned long b)
{
  return __builtin_s390_bextg (a, b); /* { dg-error "builtin '__builtin_s390_bextg' requires z17 or higher" } */
}
