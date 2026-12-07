/* { dg-do run { target int128 } } */
/* { dg-options "-O2 -Wno-sync-nand -mcx16" } */

#define T unsigned __int128
#define NO_ATOMIC
#define SKIP !__builtin_cpu_supports ("cmpxchg16b")
#include "../../gcc.dg/atomic-target-overlap-1.c"
