/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mtune=c86-4g-m7 -mtune-ctrl=^fuse_alu_and_branch_mem_imm -fdep-fusion -fdump-rtl-dep_fusion2" } */

#include "hygon-fusion-1.c"

/* { dg-final { scan-rtl-dump-times "jump_insn/s" 10 "dep_fusion2" } } */
