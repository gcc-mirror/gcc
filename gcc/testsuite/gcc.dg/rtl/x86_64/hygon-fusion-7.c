/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mtune=c86-4g-m7 -mtune-ctrl=fuse_alu_and_branch_rip_relative -fdep-fusion -fdump-rtl-dep_fusion2" } */

/* Enabling RIP-relative fusion admits cmp_rip and test_rip.  */
#include "hygon-fusion-2.c"

/* { dg-final { scan-rtl-dump-times "jump_insn/s" 2 "dep_fusion2" } } */
