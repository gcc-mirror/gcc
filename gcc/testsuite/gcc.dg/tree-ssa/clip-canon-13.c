/* { dg-do run } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -ftrapv" } */

/* ~x cannot overflow, so the complement spelling is still a clamp with
   -ftrapv, also at the minimum.  */

#include "clip-canon-12.c"
