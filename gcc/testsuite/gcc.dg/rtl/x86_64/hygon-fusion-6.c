/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mtune=c86-4g-m4 -fdep-fusion -fdump-rtl-dep_fusion2" } */

/* Dharma has the same documented restrictions as Chengdu.  */
#include "hygon-fusion-1.c"
#include "hygon-fusion-2.c"

/* { dg-final { scan-rtl-dump-times "jump_insn/s" 14 "dep_fusion2" } } */
