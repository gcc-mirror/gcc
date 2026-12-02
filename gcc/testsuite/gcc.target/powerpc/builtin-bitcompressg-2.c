/* { dg-do compile { target { power10_ok && lp64 } } } */
/* { dg-options "-O2 -mdejagnu-cpu=power10" } */
/* { dg-final { scan-assembler-times "pextd" 7 } } */

#include "../../c-c++-common/builtin-bitcompressg-1.c"
