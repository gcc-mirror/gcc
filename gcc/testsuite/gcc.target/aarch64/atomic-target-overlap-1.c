/* { dg-do run { target aarch64*-*-linux* } } */
/* { dg-options "-O2 -Wno-sync-nand -march=armv8-a+lse" } */

#include <sys/auxv.h>
#define SKIP !(getauxval (AT_HWCAP) & HWCAP_ATOMICS)
#include "../../gcc.dg/atomic-target-overlap-1.c"
