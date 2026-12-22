/* { dg-do run } */
/* { dg-options "-O0 -msse4.2 -mno-avx -fno-trapping-math" } */
/* { dg-require-effective-target sse4 } */

#define CHECK_H "sse4_2-check.h"
#define TEST sse4_2_test

#include "vect-ltgt-uneq-O0-1.c"
