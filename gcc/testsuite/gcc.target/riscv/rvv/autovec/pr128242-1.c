/* PR target/128242 */
/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d -O3 -fno-vect-cost-model -std=gnu99" } */

#include "pr128242.h"

/* The four vector amounts and the two scalar amounts keep vwsll and
   clear the lanes whose amount is too big, with vmsgtu and vmerge or
   with vand.  The immediate amounts that are too big give zero.  */

/* { dg-final { scan-assembler-times {\mvwsll\.vv\M} 4 } } */
/* { dg-final { scan-assembler-times {\mvwsll\.vx\M} 2 } } */
/* { dg-final { scan-assembler-times {\mvwsll\.vi\M} 4 } } */
/* { dg-final { scan-assembler-times {\mvmsgtu\.v[ix]\M} 4 } } */
/* { dg-final { scan-assembler-times {\mvmerge\.vim\M} 4 } } */
/* { dg-final { scan-assembler-times {\mvand\.vx\M} 2 } } */
