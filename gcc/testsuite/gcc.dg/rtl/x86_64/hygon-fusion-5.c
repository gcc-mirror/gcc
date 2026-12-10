/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mtune=c86-4g-m8 -fdep-fusion -fdump-rtl-dep_fusion2" } */

/* Suzhou supports register/memory forms.  Check the excluded encodings
   and that memory/immediate forms are still ungrouped.  */
#include "hygon-fusion-1.c"
#include "hygon-fusion-2.c"

/* { dg-final { scan-rtl-dump-times "jump_insn/s" 10 "dep_fusion2" } } */
