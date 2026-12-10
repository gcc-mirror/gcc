/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mtune=znver3 -fdep-fusion -fdump-rtl-dep_fusion2" } */

/* Admit the eleven non-RIP-relative memory/register forms, including
   the long pair.  */
#include "hygon-fusion-1.c"
#include "hygon-fusion-2.c"

/* { dg-final { scan-rtl-dump-times "jump_insn/s" 11 "dep_fusion2" } } */
