// P3666R5 - Bit-precise integers
// { dg-do run { target c++11 } }
// { dg-options "-Wno-c++29-extensions" }
// { dg-require-effective-target bitint }
/* { dg-require-effective-target fenv_exceptions } */
/* { dg-add-options ieee } */

#include "../../gcc.dg/bitint-29.c"
