/* { dg-do compile } */
/* { dg-options "-O2 -march=z13 -mzvector" } */

/* Test vector intrinsics.  Use variable name `cc` here to document/test that
   we do not collide with the variable definition in the __extension__.  */

#include <vecintrin.h>
int test_vec_all_nan (vector double cc) { return vec_all_nan (cc); }
int test_vec_all_numeric (vector double cc) { return vec_all_numeric (cc); }
int test_vec_any_nan (vector double cc) { return vec_any_nan (cc); }
int test_vec_any_numeric (vector double cc) { return vec_any_numeric (cc); }
