/* PR target/128242 */
/* { dg-do compile } */
/* { dg-options "-march=rv32gcv_zvbb -mabi=ilp32d -O3 -fno-vect-cost-model -std=gnu99" } */

#include "pr128242.h"

/* As pr128242-1.c, for rv32, where the 16-bit scalar amount is DImode
   and is compared through its low part without a branch.  */

/* { dg-final { scan-assembler-times {\mvwsll\.vv\M} 4 } } */
/* { dg-final { scan-assembler-times {\mvwsll\.vx\M} 2 } } */
/* { dg-final { scan-assembler-times {\mvwsll\.vi\M} 4 } } */
/* { dg-final { scan-assembler-times {\mvmsgtu\.v[ix]\M} 4 } } */
/* { dg-final { scan-assembler-times {\mvmerge\.vim\M} 4 } } */
/* { dg-final { scan-assembler-times {\mvand\.vx\M} 2 } } */
/* { dg-final { scan-assembler-times {\msltiu\M} 2 } } */
