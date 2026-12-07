/* As atomic-target-overlap-1.c, but through the library calls.  */
/* { dg-do run } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -fno-inline-atomics" } */
/* { dg-additional-sources "atomic-target-overlap-2-aux.c" } */

#define NO_SYNC
#include "atomic-target-overlap-1.c"
