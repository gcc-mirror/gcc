/* Test warnings for implicit conversions involving
   no_implicit_truncation types are disabled by
   -Wno-conversion-attribute.  */
/* { dg-do compile } */
/* { dg-options "-Wno-conversion-attribute" } */

#include "no_implicit_truncation-1.c"
