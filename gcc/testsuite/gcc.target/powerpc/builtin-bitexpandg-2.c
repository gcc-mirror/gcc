/* { dg-do compile { target { power10_ok && lp64 } } } */
/* { dg-options "-O2 -mdejagnu-cpu=power10" } */
/* { dg-final { scan-assembler-times "pdepd" 7 } } */

#include "../../c-c++-common/builtin-bitexpandg-1.c"
