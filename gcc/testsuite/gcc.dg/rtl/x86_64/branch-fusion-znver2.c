/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mtune=znver2 -fdep-fusion -fdump-rtl-dep_fusion2" } */

/* The memory operand of TEST is nested inside AND.  */
#include "hygon-fusion-1.c"
#include "hygon-fusion-2.c"

/* { dg-final { scan-rtl-dump-not "jump_insn/s" "dep_fusion2" } } */
